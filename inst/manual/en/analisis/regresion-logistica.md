# Logistic regression

The **Logistic regression** analysis (Regression menu) models a categorical dependent variable. The type of model is inferred from the variable:

| Dependent variable | Model |
|---|---|
| Two categories | Binary: probability of one category (the event). |
| Ordinal with more than two categories | Ordinal proportional odds (logit or probit). |
| Nominal with more than two categories | Multinomial: each category against the reference one. |

Predictors, interactions and blocks work as in [linear regression](#cap-regresion-lineal).

## Variables

- **Dependent variable:** nominal or ordinal.
- **Predictors** (and blocks 2 and 3) and **Interactions**, as in linear regression. Categorical ones enter with dummy coding.

## Computation

- **Binary:** maximum likelihood, like R's `glm()` (binomial family); *B*, *SE*, Wald *z* and *p*. The probability of the category that is not the reference one (by default, the second) is modeled.
- **Firth's correction (binary, optional):** penalized maximum likelihood (Firth, 1993), which gives finite estimates with complete or quasi-complete separation and reduces bias with small samples or rare events (Heinze & Schemper, 2002). With it, the fit and the CIs (by profile penalized likelihood) use the penalized likelihood, as logistf does.
- **Ordinal:** like `MASS::polr()`, with thresholds and slopes; a positive *B* indicates higher categories.
- **Multinomial:** Newton-Raphson for the multinomial logit, with the standard errors from the observed information (like `nnet::multinom()`).
- **Confidence intervals of *B* and OR:** by profile likelihood by default (Venzon & Moolgavkar, 1988), like R's `confint()`; they do not assume that *B* is normally distributed and behave better with small samples or large effects. Wald, as an option.
- **Model test:** likelihood ratio χ² against the null model and, between blocks, difference in −2LL.
- **Pseudo-*R*²:** McFadden, Cox-Snell, Nagelkerke and Tjur (binary), like the performance package.
- **Fit:** Hosmer-Lemeshow with deciles of probability and le Cessie-van Houwelingen (ungrouped residuals; Hosmer et al., 1997), which does not depend on how the groups are formed.
- **Collinearity:** in the binary and ordinal models, the VIF is computed from the covariances of the model coefficients (Fox & Monette, 1992), like `car::vif()`: it shows how much collinearity inflates the variance of each coefficient in that model. As an option, and always in the multinomial model, it is computed among the predictors only, as in linear regression.
- **Proportional odds:** Brant's (1990) test, omnibus and by predictor (logit link only).
- **Classification:** classification table (for binary models, with the chosen cut-off; for the others, the most probable category) and area under the ROC curve with the standard error of DeLong et al. (1988).

## Options

<!-- comet:opciones logreg -->

## Results

### Example: binary

What predicts belonging to the treatment group? (Illustrative example: in the data, group is an assigned condition.) With `grupo` as the dependent variable and `ansiedad_pre` and `edad` as predictors:

<!-- comet:resultado {"analysis": "logreg", "options": {"dv": "grupo", "block1": ["ansiedad_pre", "edad"]}} -->

The OR of a quantitative predictor is the factor by which the odds of the event are multiplied for each additional unit of the predictor; a CI that includes 1 is compatible with no effect.

## References

Brant, R. (1990). Assessing proportionality in the proportional odds model for ordinal logistic regression. *Biometrics, 46*(4), 1171–1178.

DeLong, E. R., DeLong, D. M., & Clarke-Pearson, D. L. (1988). Comparing the areas under two or more correlated receiver operating characteristic curves: A nonparametric approach. *Biometrics, 44*(3), 837–845.

Firth, D. (1993). Bias reduction of maximum likelihood estimates. *Biometrika, 80*(1), 27–38.

Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics. *Journal of the American Statistical Association, 87*(417), 178–183.

Heinze, G., & Schemper, M. (2002). A solution to the problem of separation in logistic regression. *Statistics in Medicine, 21*(16), 2409–2419.

Hosmer, D. W., Hosmer, T., le Cessie, S., & Lemeshow, S. (1997). A comparison of goodness-of-fit tests for the logistic regression model. *Statistics in Medicine, 16*(9), 965–980.

Hosmer, D. W., & Lemeshow, S. (1980). Goodness of fit tests for the multiple logistic regression model. *Communications in Statistics: Theory and Methods, 9*(10), 1043–1069.

Nagelkerke, N. J. D. (1991). A note on a general definition of the coefficient of determination. *Biometrika, 78*(3), 691–692.

Venzon, D. J., & Moolgavkar, S. H. (1988). A method for computing profile-likelihood-based confidence intervals. *Journal of the Royal Statistical Society: Series C, 37*(1), 87–94.
