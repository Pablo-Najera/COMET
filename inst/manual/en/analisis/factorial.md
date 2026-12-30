# Factor analysis

The **Factor analysis** (Psychometrics menu) estimates common factor models with lavaan. A single analysis brings together four types, which share the input, the estimators and the output:

| Type | What it does |
|---|---|
| **EFA** (exploratory) | All loadings free; the solution is rotated. |
| **CFA** (confirmatory) | Each item loads only on the factors indicated. |
| **RFA** (regularized) | The main loadings are free and the cross-loadings are penalized: from little penalty (close to EFA) to a lot (CFA). |
| **ECFA** (exploratory-confirmatory) | An EFA is estimated, the loadings that are not relevant are fixed to 0 and the resulting CFA is estimated. |

In addition, the **structure** of the factors can be correlated factors, **bifactor** or **second order**, and CFA can test **measurement invariance** between groups or between occasions.

## Variables and model

- **Items:** continuous or ordinal variables.
- **Groups (measurement invariance):** grouping variable for invariance between groups; it appears when that is chosen.
- **Factors and their items:** in CFA and RFA, the model (each factor with its items); with target rotation, the target matrix. The *Add factor* button adds a row.
- **lavaan syntax (optional):** if written, it replaces the defined factors; it is applied when leaving the box or with Ctrl + Enter.

## Computation

### Estimation

- **Estimators:** ML, MLR, ULS, ULSM, ULSMV, WLS, WLSM and WLSMV. In automatic mode, ML with quantitative items and ULSMV (polychoric correlations with robust corrections) if any is ordinal.
- **Missing values:** listwise deletion or full information maximum likelihood (ML and MLR).
- **EFA:** lavaan's `efa()` blocks, with GPArotation's rotation: oblimin (quartimin) by default, geomin, promax or target (partially specified: free where the item belongs to the factor, 0 elsewhere), and the orthogonal varimax, quartimax, geomin and target. The factors are oriented so that most of their loadings are positive.
- **RFA:** lasso or MCP penalty on the cross-loadings (Jacobucci et al., 2016; Huang et al., 2017; Scharf & Nestler, 2019), estimated with a Newton-type algorithm like the lslx package. The penalty is chosen by BIC or with a slider: 0, the smallest penalty (close to EFA); 100, all cross-loadings at 0 (CFA).
- **ECFA:** the relevant loadings are chosen by their contribution to the *R*² of the item (with the minimum proportion of communality φ chosen by BIC) or by their significance (nominal or with Bonferroni); each item always keeps its largest loading.
- **ECFA with sample splitting:** instead of fitting the EFA and the CFA to the same data (which gives an optimistic fit), the sample is split at random: the EFA and the choice of loadings use one part and the CFA the other. This is repeated at least 100 times. In each replication, the factors are aligned with those of the whole sample (Tucker congruence) so that they do not change order or sign. The results are the proportion of replications in which each loading is retained, how many reproduce the whole-sample structure, the CFA fit in the other part (median and 2.5th and 97.5th percentiles) and a plot of the loadings across replications. With the *R*² rule and φ chosen by BIC, each replication fits many CFAs and it may take a few minutes.

### Fit

χ² (scaled with the robust estimators), *df*, *p*, CFI, TLI, RMSEA with 90 % CI and SRMR, in their robust versions when lavaan provides them. By default, also the unbiased SRMR with CI and its test of close fit (Maydeu-Olivares, 2017). Optionally: the traditional indices (GFI, AGFI, NFI, IFI, RFI, PNFI, PGFI), AIC and BIC, the residual correlations (highlighting those larger than .10; Kline, 2016) and the modification indices.

In EFA with ML, χ² has **Bartlett's correction** (1951), which avoids rejecting the model too often in small samples; it also applies to CFI, TLI and RMSEA, and can be turned off. With robust estimators, CFI, TLI and RMSEA are the **robust** ones, which estimate the population value (Savalei, 2021); the scaled ones, which tend to look better with ordinal items, are an option.

### Bifactor and second order

- **Bifactor:** general and specific factors, orthogonal. In CFA, the full model; in EFA, the exploratory bifactor solution with SLiD (by default; García-Garzón et al., 2019), Schmid-Leiman (1957) or Jennrich and Bentler's (2011) bi-quartimin, with several random starts.
- **Second order:** the first-order factors depend on one or more second-order factors (with two first-order factors, their loadings are set equal to identify the model).
- **Bifactor indices** (Rodriguez et al., 2016): ω~h~, ω~s~, ECV, PUC, *H* and FDI², I-ECV of each item and the bias of the loadings of a unidimensional model (ARPB). The option *Compare with the other structures* also fits the unidimensional, correlated factors and second-order models.

### Measurement invariance

With CFA, between groups or longitudinal (the same items on several occasions), with `semTools::measEq.syntax()`. The steps (configural, metric, scalar and, optionally, strict) add equalities to the previous one and are compared with the likelihood ratio test and with the criteria of Chen (2007) or Cheung and Rensvold (2002). Parameters can be freed (partial invariance), and you can see the score tests of those that improve fit the most, the latent means and variances and the effect size of non-invariance dMACS (Nye & Drasgow, 2011).

### Reliability and scores

- **α** and **ω** (McDonald, 1999) of each factor, with the unstandardized solution and the error covariances, like `semTools::compRelSEM()`, and of the total score.
- Hancock and Mueller's (2001) ***H*** and **FDI²** (reliability of the regression factor scores; it matches ORION), with **SR** and **EPTD** (Ferrando & Lorenzo-Seva, 2018).
- **Added value of subscores** (Haberman, 2008).
- **Adequacy of the data:** KMO and Bartlett's test, like psych.

## Options

<!-- comet:opciones factor -->

## Results

### Example: EFA

The coping questionnaire with three factors and oblimin rotation:

<!-- comet:resultado {"analysis": "factor", "options": {"items": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4", "evi1", "evi2", "evi3", "evi4"], "n_factors": 3, "estimator": "ML"}} -->

The loadings matrix shows the pattern (loadings of each item on each factor), colored by default according to their size, and the communality *h*²; the correlations between factors show whether the oblique rotation was justified. The explained variance table gives, for each factor, the sum of its squared loadings, its percentage and the cumulative percentage; with correlated factors, each factor's sum is diag(ΦΛ′Λ), as in psych and jamovi, which splits the variance the factors share, so the cumulative value reaches the total common variance (the mean communality).

### Example: bifactor CFA

The well-being scale, with a general factor and three specific ones:

<!-- comet:resultado {"analysis": "factor", "options": {"items": ["bie_emo1", "bie_emo2", "bie_emo3", "bie_emo4", "bie_soc1", "bie_soc2", "bie_soc3", "bie_soc4", "bie_psi1", "bie_psi2", "bie_psi3", "bie_psi4"], "model": "cfa", "structure": "bifactor", "estimator": "ML", "factors": [{"name": "Emotional", "items": ["bie_emo1", "bie_emo2", "bie_emo3", "bie_emo4"]}, {"name": "Social", "items": ["bie_soc1", "bie_soc2", "bie_soc3", "bie_soc4"]}, {"name": "Psychological", "items": ["bie_psi1", "bie_psi2", "bie_psi3", "bie_psi4"]}]}} -->

The bifactor indices summarize how much of the common variance the general factor explains (ECV) and how reliable the total score (ω~h~) and those of the specific factors are once the general one is removed (ω~s~).

## References

Bartlett, M. S. (1951). The effect of standardization on a χ² approximation in factor analysis. *Biometrika, 38*(3–4), 337–344.

Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of measurement invariance. *Structural Equation Modeling, 14*(3), 464–504.

Cheung, G. W., & Rensvold, R. B. (2002). Evaluating goodness-of-fit indexes for testing measurement invariance. *Structural Equation Modeling, 9*(2), 233–255.

Ferrando, P. J., & Lorenzo-Seva, U. (2018). Assessing the quality and appropriateness of factor solutions and factor score estimates in exploratory item factor analysis. *Educational and Psychological Measurement, 78*(5), 762–780.

García-Garzón, E., Abad, F. J., & Garrido, L. E. (2019). Searching for G: A new evaluation of SLi-D as an exploratory bifactor method. *Methodology, 15*(2), 45–56.

Haberman, S. J. (2008). When can subscores have value? *Journal of Educational and Behavioral Statistics, 33*(2), 204–229.

Hancock, G. R., & Mueller, R. O. (2001). Rethinking construct reliability within latent variable systems. In R. Cudeck, S. du Toit, & D. Sörbom (Eds.), *Structural equation modeling: Present and future* (pp. 195–216). Scientific Software International.

Huang, P.-H., Chen, H., & Weng, L.-J. (2017). A penalized likelihood method for structural equation modeling. *Psychometrika, 82*(2), 329–354.

Jacobucci, R., Grimm, K. J., & McArdle, J. J. (2016). Regularized structural equation modeling. *Structural Equation Modeling, 23*(4), 555–566.

Jennrich, R. I., & Bentler, P. M. (2011). Exploratory bi-factor analysis. *Psychometrika, 76*(4), 537–549.

Kline, R. B. (2016). *Principles and practice of structural equation modeling* (4th ed.). Guilford.

Maydeu-Olivares, A. (2017). Assessing the size of model misfit in structural equation models. *Psychometrika, 82*(3), 533–558.

McDonald, R. P. (1999). *Test theory: A unified treatment*. Lawrence Erlbaum.

Nye, C. D., & Drasgow, F. (2011). Effect size indices for analyses of measurement equivalence. *Journal of Applied Psychology, 96*(5), 966–980.

Rodriguez, A., Reise, S. P., & Haviland, M. G. (2016). Evaluating bifactor models: Calculating and interpreting statistical indices. *Psychological Methods, 21*(2), 137–150.

Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. *Journal of Statistical Software, 48*(2), 1–36.

Savalei, V. (2021). Improving fit indices in structural equation modeling with categorical data. *Multivariate Behavioral Research, 56*(3), 390–407.

Scharf, F., & Nestler, S. (2019). Should regularization replace simple structure rotation in exploratory factor analysis? *Structural Equation Modeling, 26*(4), 576–590.

Schmid, J., & Leiman, J. M. (1957). The development of hierarchical factor solutions. *Psychometrika, 22*(1), 53–61.
