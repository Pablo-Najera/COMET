# Mixed models

The **Mixed models** analysis (its own menu in the ribbon) fits multilevel models: they explain a variable when the cases are grouped and, therefore, not independent. It is useful for patients in centers, students in classrooms and schools, repeated measures of the same subjects, or subjects who respond to the same stimuli.

A single analysis covers every case: choose the type of dependent variable and, in a card per level, which effects the model has.

## Before starting: the format of the data

Each row is an observation (**long** format). If the measures of a subject are in several columns, turn them into rows first with **Data > Restructure** (see the [Data](#cap-datos) chapter). Unlike in repeated-measures ANOVA, a subject with a missing measure keeps the others.

## Variables

- **Dependent variable** and its **type:** continuous, binary, counts, successes out of a total, proportions between 0 and 1, or times.
- **Grouping variables:** those that identify the groups of each level. One is enough for two levels.
- **Categorical IVs** and **continuous IVs**, at any level.

| Type | Distribution and link | Alternatives |
|---|---|---|
| Continuous | Normal | |
| Binary | Binomial, logit | Probit |
| Counts | Poisson, log | Negative binomial; excess zeros |
| Successes out of a total | Binomial, logit | Probit |
| Between 0 and 1 | Beta, logit | Ordered beta, if there are values equal to 0 and to 1 |
| Times | Gamma, log | Lognormal |

The “Times” type is for complete durations. With censored cases (the event has not happened yet), a survival analysis is needed.

## Model specification

This section has a card per level, from the broadest grouping to the observation, and another for each crossed grouping. COMET works out from the data which grouping is within which and the level of each IV: an IV that does not change within a center (e.g., its size) is at the level of the centers. Everything can be corrected in the card itself.

![Cards of the levels and of the crossed groupings](img/en/modelos-mixtos.png)

- **Nested or crossed.** Classrooms are nested in schools if each belongs to only one. They are crossed if the groups of one are combined with those of the other, such as subjects and stimuli. If the identifier is repeated (classroom 1 of each school), the data cannot tell them apart, and the card asks. Up to 5 levels, counting the observation, and 3 crossed groupings are allowed.
- **Random intercepts:** each group has its own mean. They are selected by default.
- **Random slopes:** the effect of an IV changes from one group to another. Only IVs that change within the groups are offered.
- **Correlations between them:** allows intercepts and slopes to be related. It is selected by default; without it, the result depends on where the 0 of the IV is.
- **Explains the intercept:** the effect of an IV of that level on the mean of the groups.
- **Explains the slope of…:** cross-level interaction. The higher-level IV moderates the effect of the lower-level IV.
- **Center:** at the grand mean or at the group mean. At the group mean, the coefficient carries only the within-group effect; adding the mean as a predictor separates it from the between-group effect (Enders & Tofighi, 2007).

Below the cards, the model is written by levels and combined, and changes with every checkbox.

## Computation

- **Estimation:** REML or ML in linear models (continuous or lognormal variable), with lme4 (Bates et al., 2015). In the others, ML with the Laplace approximation, with lme4 or, for models that it does not estimate, glmmTMB (Brooks et al., 2017).
- **Tests:** in linear models, *F* and *t* with Satterthwaite (Kuznetsova et al., 2017) or Kenward-Roger (1997) degrees of freedom. In the others, Wald (*z* and χ²) or likelihood ratio. Omnibus tests are type III.
- **ICC:** computed in the null model. It is the correlation between two observations of the same group; with several nested levels, it adds the variances of the higher levels. With non-continuous variables, it is on the link scale.
- **Marginal and conditional *R*²:** Nakagawa et al. (2017), with Johnson's (2014) extension for random slopes. The variance of the slopes counts whether or not they are correlated with the intercepts.
- **Tests of the random effects:** a variance cannot be negative, so the usual *p* is too high. It is corrected with a mixture of χ² distributions (Stram & Lee, 1994).
- **AIC and BIC:** with ML, so that models with different IVs can be compared. A note gives those of REML, which are the ones other programs show.
- **Fit of the distribution:** randomized quantile residuals (Dunn & Smyth, 1996).
- ***d*:** difference divided by the square root of the sum of all variances, including those of the random effects (Westfall et al., 2014).

## If there are warnings

- **The model has not converged.** COMET has already tried other optimizers. Centering or rescaling the continuous IVs, or simplifying the random effects, usually helps.
- **Singular fit.** A variance is estimated as 0 or a correlation as ±1: the data do not give enough information about that effect. The warning says which one. COMET does not remove it by itself.
- **Few groups.** With fewer than 5, the between-group variance is estimated very poorly; it is preferable to include the variable as a factor. With fewer than 30, Kenward-Roger is advisable.

## Options

<!-- comet:opciones mixed -->

## Results

### Example: repeated measures

Does anxiety change over time differently in each group? The example data have been restructured to long format, with a row per person and time point. The grouping is `id`, the factors are `tiempo` (level 1) and `grupo` (level of `id`), and `grupo` explains the slope of `tiempo`:

<!-- comet:resultado {"analysis": "mixed", "long": {"sets": {"ansiedad": ["ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"]}, "index": "tiempo(pre, post, seguimiento)", "id": "id"}, "options": {"dv": "ansiedad", "cluster": "id", "factors": ["tiempo", "grupo"], "design": [{"k": "mod", "a": "grupo", "b": "tiempo", "v": true}]}} -->

The `tiempo × grupo` interaction indicates whether the change differs between the groups. The ICC indicates how much of the variance is due to stable differences between people.

## References

Bates, D., Mächler, M., Bolker, B., & Walker, S. (2015). Fitting linear mixed-effects models using lme4. *Journal of Statistical Software, 67*(1), 1–48.

Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A., Berg, C. W., Nielsen, A., Skaug, H. J., Mächler, M., & Bolker, B. M. (2017). glmmTMB balances speed and flexibility among packages for zero-inflated generalized linear mixed modeling. *The R Journal, 9*(2), 378–400.

Dunn, P. K., & Smyth, G. K. (1996). Randomized quantile residuals. *Journal of Computational and Graphical Statistics, 5*(3), 236–244.

Enders, C. K., & Tofighi, D. (2007). Centering predictor variables in cross-sectional multilevel models: A new look at an old issue. *Psychological Methods, 12*(2), 121–138.

Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics. *Journal of the American Statistical Association, 87*(417), 178–183.

Johnson, P. C. D. (2014). Extension of Nakagawa & Schielzeth’s *R*²~GLMM~ to random slopes models. *Methods in Ecology and Evolution, 5*(9), 944–946.

Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed effects from restricted maximum likelihood. *Biometrics, 53*(3), 983–997.

Kubinec, R. (2023). Ordered beta regression: A parsimonious, well-fitting model for continuous data with lower and upper bounds. *Political Analysis, 31*(4), 519–536.

Kuznetsova, A., Brockhoff, P. B., & Christensen, R. H. B. (2017). lmerTest package: Tests in linear mixed effects models. *Journal of Statistical Software, 82*(13), 1–26.

Nakagawa, S., Johnson, P. C. D., & Schielzeth, H. (2017). The coefficient of determination *R*² and intra-class correlation coefficient from generalized linear mixed-effects models revisited and expanded. *Journal of the Royal Society Interface, 14*(134), Article 20170213.

Raudenbush, S. W., & Bryk, A. S. (2002). *Hierarchical linear models: Applications and data analysis methods* (2nd ed.). Sage.

Stram, D. O., & Lee, J. W. (1994). Variance components testing in the longitudinal mixed effects model. *Biometrics, 50*(4), 1171–1177.

Westfall, J., Kenny, D. A., & Judd, C. M. (2014). Statistical power and optimal design in experiments in which samples of participants respond to samples of stimuli. *Journal of Experimental Psychology: General, 143*(5), 2020–2045.
