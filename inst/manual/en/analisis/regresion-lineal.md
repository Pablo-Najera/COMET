# Linear regression

The **Linear regression** analysis (Regression menu) fits an ordinary least squares model with quantitative and categorical predictors, interactions and blocks (hierarchical regression), with assumption diagnostics, influential cases and saved variables.

## Variables

- **Dependent variable:** continuous.
- **Predictors:** continuous, ordinal or nominal. Categorical ones enter with dummy coding, against the reference category (the first, by default).
- **Predictors added in blocks 2 and 3:** hierarchical regression; each block adds predictors to the previous one and the change in *R*² is reported.
- **Interactions:** two- or three-way between the predictors; each one enters in the block of its last component. With interactions, it is advisable to centre the quantitative predictors.

Cases with any missing value in the variables of the model are excluded, so that all blocks use the same cases.

## Computation

- **Coefficients and fit:** *B*, *SE*, *t*, *p*, *R*², adjusted *R*², standard error of the estimate and *F*, like R's `lm()`. The change in *R*² between blocks, with the model comparison *F*, like `anova(m1, m2)`.
- **β:** *B* · *SD*(*x*) / *SD*(*y*) in each column of the design, like SPSS and `parameters::standardize_parameters(method = "basic")`; for dummy variables (0/1), partially standardized β, *B* / *SD*(*y*).
- **Partial and semipartial correlations:** *t* / √(*t*² + *df*) and *t* · √((1 − *R*²)/*df*).
- **Cohen's *f*²** of each block: Δ*R*² / (1 − *R*²). The CI of *R*² is obtained from the noncentral *F*.
- **Assumptions:** Shapiro-Wilk of the residuals; Koenker's studentized Breusch-Pagan; Durbin-Watson (it only makes sense with data ordered in time); tolerance and VIF of each column of the design.
- **HC3 robust standard errors** (MacKinnon & White, 1985): they replace the classical ones in the *t*, *p* and CI of the coefficients.
- **Outliers and influential cases:** those with |studentized residual| > 3 or Cook's distance > 4/*n*.

The results have been validated against R's `lm()`, `anova()`, `AIC()`, `BIC()` and `cooks.distance()` and against the parameters, performance, sandwich and lmtest packages.

## Options

<!-- comet:opciones linreg -->

## Results

### Example: hierarchical regression

Does group predict anxiety after the intervention, controlling for prior anxiety? With `ansiedad_post` as the dependent variable, `ansiedad_pre` in block 1 and `grupo` in block 2:

<!-- comet:resultado {"analysis": "linreg", "options": {"dv": "ansiedad_post", "block1": ["ansiedad_pre"], "block2": ["grupo"]}} -->

The fit table gives the *R*² of each block and its change; the coefficients table, the final model (or all the blocks, with the corresponding option). The coefficient of group is the adjusted difference between the treatment group and the reference one (control).

## References

Breusch, T. S., & Pagan, A. R. (1979). A simple test for heteroscedasticity and random coefficient variation. *Econometrica, 47*(5), 1287–1294.

Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2nd ed.). Lawrence Erlbaum.

Cook, R. D. (1977). Detection of influential observation in linear regression. *Technometrics, 19*(1), 15–18.

Koenker, R. (1981). A note on studentizing a test for heteroscedasticity. *Journal of Econometrics, 17*(1), 107–112.

MacKinnon, J. G., & White, H. (1985). Some heteroskedasticity-consistent covariance matrix estimators with improved finite sample properties. *Journal of Econometrics, 29*(3), 305–325.
