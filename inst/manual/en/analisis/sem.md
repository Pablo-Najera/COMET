# Structural equation models (SEM)

The **Structural equation models** analysis (SEM button in the Analyses ribbon) estimates relationships between observed and latent variables: a **measurement model** (each latent variable with its indicators, as in CFA) and a **structural model** (direct effects, covariances and indirect effects between the variables). Without latent variables, it is a path analysis. It is estimated with lavaan (Rosseel, 2012).

## How the model is specified

1. **Variables.** In "Indicators of the latent variables", the items that measure the latent variables; in "Observed variables of the structural model", those that enter as they are (also nominal ones, which enter as dummy variables: see below); in "Groups (multigroup)", if wanted, the grouping variable (multigroup, below).
2. **Measurement model.** "Latent variables and their indicators": each latent variable with its name and its indicators (the name cannot be the same as that of a variable in the data).
3. **Roles.** Each variable (latent or observed) is put in one of two boxes, which give its starting role:
   - **exogenous:** does not receive effects; it is drawn on the left;
   - **endogenous:** receives effects; on the right. If it also produces effects, it acts as a **mediator** and is drawn in the middle, in columns according to the longest path that reaches it (in X → M1 → M2 → Y, M2 is to the right of M1).

   The role adapts to the effects: if an exogenous variable receives an effect, it becomes endogenous (with a warning: its covariances with the exogenous variables are no longer estimated and its variance becomes a residual variance), and if it stops receiving it, it is exogenous again. The endogenous variables of the box remain so even if they do not receive effects yet. **Nominal** variables cannot receive effects: they enter as dummy variables, which can only be predictors or moderators.
4. **Effects and covariances.** You choose the type ("Effect →", "Covariance ↔" or "Interaction ×", in point 6), one or more sources and targets, and "Add" creates all the combinations that make sense. An effect can be added between any two variables of the model, except towards a nominal one and without cycles. An effect is also created by **dragging in the diagram** from one variable to another.
   - **Covariances among exogenous variables:** they are all there **by default** (as in lavaan and Mplus), because removing one assumes that those two variables are unrelated in the population; in a moderation, X, W and X × W must covary. They appear in the list as "by default" and are removed one by one with × (or with Correlate in the diagram); with three or more exogenous variables, "Remove all" and "Add all" do it at once. If any between observed variables is removed, their variances and covariances are estimated (`fixed.x = FALSE`), which also assumes normality of the exogenous variables.
   - **Residual correlations:** with "Covariance ↔" between two endogenous variables, their residuals are correlated (for example, of two parallel mediators). An exogenous variable cannot be correlated with the residual of an endogenous one.
5. **Equalities.** "Equalities" lists all the parameters of the model that can be made equal, with filters by type (effects, loadings, covariances, correlated errors, variances, intercepts and means with multigroup, and thresholds with ordinal indicators) and a search box. With two or more parameters of the **same type** checked, "Equal" estimates them as equal (they carry the same letter); "Free" removes the equality. Equal loadings give, for example, a tau-equivalent model; equal error variances, parallel indicators.
6. **Interactions.** With the "Interaction ×" type you choose the focal variable, the **moderator** and the target; the product and, if missing, the two main effects are added. Between observed variables, the product is computed with the mean-centered variables (default option). With any latent variable, the latent product is measured with **product indicators** with double mean centering: matched if the two latent variables have the same number of indicators and all with all if not (with the errors of those sharing an indicator of a latent variable correlated).
7. **Multigroup.** With a variable in "Groups (multigroup)", the model is estimated in each group. "Equal across groups" fixes an effect as equal in all of them.

The **diagram** is drawn in the viewer while the model is being specified, without estimating. Moderations are drawn with an arrow from the moderator to the middle of the effect it moderates. In the corner of the diagram, **Connect**, **Correlate** or **Move**; **Reset layout** goes back to the automatic layout; **Undo** and **Redo** (Ctrl + Z and Ctrl + Y) are the same as in the top bar: they undo or repeat the last change, including those made in the diagram, and **Estimate** estimates the model without going back to the options panel.

- **Select:** click on a variable or an indicator; dragging over an empty area draws a rectangle that selects everything it touches. With Ctrl (or Shift) pressed, each click or rectangle adds to the selection (and clicking something already selected removes it). Clicking an empty area or Esc clears the selection.
- **Connect:** dragging from one variable to another creates an effect; if you drag from a selected variable, it is created from all the selected ones. Drawing an effect that already exists **removes it**, and drawing it the other way **reverses it**. Dropping on an **arrow** (it is highlighted when you pass over it) makes the dragged variables **moderate** that effect: the interaction and the direct effect of the moderator are added. Dropping it again on the same arrow removes only the moderation; drawing the direct effect again removes only that effect (with a warning: without the direct effect, the interaction is hard to interpret and depends on centering; the removed effect is not drawn).
- **Correlate:** dragging between two exogenous variables removes (or puts back) their covariance; between two endogenous variables, it adds or removes the correlation of their residuals; between two **indicators**, the correlation of their errors.
- **Remove:** a click on an arrow (effect, covariance or correlation) selects it; with Ctrl several are selected, and **Delete** removes them.
- **Move:** dragging places the variable or the indicator where it is dropped; with several selected, they all move at once. The indicators go with their latent variable. Each arc (covariance or correlation between errors) has a dot at its center: dragging it moves the arc farther away or closer, for example so that the values do not overlap. The positions and arcs are saved with the project; **Reset layout** returns them to their automatic shape.
- **Faint covariances** (on by default): draws the covariances among the exogenous variables in gray. The arcs always go behind the variables. In the options they can also be left undrawn. None of this changes the model.

With "Show the indicators in the diagram" turned off, only the latent variables are drawn (useful with many items). Like all plots, it can be resized by dragging its bottom right corner. The degrees of freedom are shown below. Variables with a role but without any effect do not enter the model (a note says so).

### Importing the measurement model and writing the syntax

- **Import from a Factor analysis…** copies the measurement model of one or more factor analyses of the project (from a CFA, its factors; from an EFA, each item in the factor on which it loads most), with the error correlations and the estimator. In the window, each analysis appears with the names of its factors. If two factors have the same name, the second is renamed ("apo (2)"); if an item ends up in more than one factor, a warning is shown. It is a copy: if the Factor analysis changes later, the SEM model does not change.
- **lavaan syntax.** If the model is written in lavaan syntax (with the names of the variables), it replaces the builder; the roles are inferred from the effects, and the parameters defined with `:=` appear in the indirect effects table. The builder is hidden but keeps what it had: **Back to the COMET builder** removes the syntax and restores it as it was (the changes made in the syntax are not passed to the builder; Undo returns to the syntax). **Switch to lavaan syntax** writes the builder's model in syntax, to edit it by hand (except interactions with latent variables, which need product indicators, and categorical variables, which need their dummy variables: these can only be specified with the builder).

## Identification

COMET checks at once, without data, whether the model is identified: it computes the rank of the matrix of derivatives of the implied variances and covariances with respect to the free parameters, at random values of the parameters. If the rank is not full, the model is not identified and the affected parameters are painted **in red** in the diagram, with a note saying which they are and the probable cause (for example, a latent variable with two indicators unrelated to other variables, or a direct effect and a covariance between the same variables). Empirical non-identification, which depends on the data (for example, a near-zero loading), only shows up when estimating: lavaan warns of negative variances or non-positive definite matrices, and COMET says so in a note.

## Estimation

Unlike the other analyses, the model is **not estimated with every change**: it is estimated when **Estimate** is pressed, in the options or in the corner of the diagram, or with **Ctrl + Enter**. Ctrl + Enter estimates the analysis where the cursor is (its options or its result) or, otherwise, the analysis open in the options panel; the mouse does not need to be over it. Meanwhile, the diagram and the identification are updated on their own. If the model is changed after estimating it, Estimate has to be pressed again; the output options (which tables are shown) do not need it.

- **Estimator:** automatic (ML; ULSMV if any variable is ordinal), ML, MLR, ULSMV or WLSMV.
- **Scale of the latent variables:** variance fixed to 1 (by default) or first loading fixed to 1. The fit, the standardized coefficients and the *R*² are the same; the units of the unstandardized coefficients change. In latent variables that receive effects, the residual variance is fixed. In multigroup models, if the loadings are equal across groups, the variance is fixed only in the first group and estimated in the others. If effects from different latent variables are set equal, the constraint does depend on the scale.
- **Latent variables with a single indicator:** as in lavaan, the error variance of the indicator is fixed at 0 (it is assumed to be measured without error, which biases its effects towards 0), with a note. If its reliability is known (e.g., its α), *Reliability of single indicators* fixes it at (1 − reliability) × its variance (Hayduk & Littvay, 2012).
- **Covariances among the exogenous variables:** free by default, as in lavaan; they can be fixed to 0.
- The residual variances of the endogenous variables are not correlated unless a covariance is requested.
- **Indirect effects:** COMET lists all the paths from one variable to another that go through mediators (also in series) and gives each indirect effect (the product of the effects along the path), the total indirect effect and the total effect. By default, their *SE*s and *p* values are computed with the delta method and their CIs by Monte Carlo (20,000 simulations, with a seed; Preacher & Selig, 2012): the parameters are simulated from their estimated normal distribution, so the CI is asymmetric like that of a product of effects, and the model is not re-estimated. Symmetric delta-method CIs or bootstrap CIs (1000 replicates by default, percentile or BCa), which take longer, can also be requested; with bootstrap, all the CIs of the output are bootstrap ones.

### Equalities

"Equal" and "Equal across groups" fix the **unstandardized** effects as equal, as in lavaan, Mplus or AMOS: the constraints are applied to the parameters of the model, and the standardized coefficients are computed afterwards with the variances of the variables. That is why two equal effects can have different βs. Equality makes sense when the variables share a metric (for example, the same effect at two time points or in two groups); with different metrics, it is advisable to standardize the observed variables beforehand or to fix the variance of the latent variables to 1.

### Interactions and moderated mediation

- **Conditional effects (simple slopes):** the effect of the focal variable at −1 SD, the mean and +1 SD of the moderator (its SDs from the data if it is observed and from the model if it is latent). The moderator has to be exogenous.
- **Moderated mediation:** if any segment of an indirect path is moderated, the indirect effect is also given at those three values of the moderator and, if only one segment is moderated, the **index of moderated mediation** (Hayes, 2015): the change in the indirect effect per unit of the moderator.
- **Simple slopes plot** (optional): predicted value of the variable that receives the effect according to the focal one, at the three values of the moderator.

### Categorical variables

A nominal variable of the structural model (or an ordinal one, with "Exogenous ordinal variables as categorical") enters as **dummy variables**: one per category except the reference one (the first or the last, according to "Reference category of the categorical variables"). In the builder and in the diagram it is a single variable; in the tables, each dummy variable appears as "variable = category" and its coefficient compares that category with the reference one.

- It can only be **exogenous**: predictor or moderator. An endogenous nominal variable would need a multinomial regression, which lavaan does not estimate.
- **Main effect:** one coefficient per category and, with three or more categories, a joint Wald **test** that they are all 0 (table "Joint tests of the categorical variables").
- **Moderator of a specific effect** ("Interaction ×" type, with the categorical variable as moderator): the effect of the focal variable **in each category**, instead of at −1 SD, the mean and +1 SD; the joint test of the interaction; and, if the effect is part of an indirect path, the indirect effect in each category and its difference from the reference category (the index of moderated mediation of each category). If the focal variable is latent, the product indicators are formed with each dummy variable, as with any observed variable.
- **Predictor of an indirect effect:** relative indirect effects, of each category against the reference one (Hayes & Preacher, 2014).
- Dummy variables are not centered: the effect of the other variable of the interaction is its effect in the reference category.
- Their β also standardizes the dummy variable, as in linear regression.

**Interaction or multigroup.** With a grouping variable (multigroup), the whole model is estimated separately in each group: all the effects, the residual variances and, without invariance, the measurement model can change; it is the option to compare the full model or to check invariance. With the categorical variable as a moderator, only the effects it moderates change, with common variances and measurement model: it is more parsimonious and has more power when the question is whether the group moderates a specific effect.

**Exogenous ordinal variables** that are not treated as categorical enter as quantitative, with their codes (lavaan does not accept ordinal predictors); ordinal variables that are indicators, mediators or endogenous are treated as ordinal (with ULSMV, if the estimator is automatic). "Switch to lavaan syntax" is not available with categorical variables, because their dummy variables are not in the data (they can be created with Compute).

### Multigroup

1. **Measurement invariance** step by step (configural, metric, scalar and, if requested, strict), with the measurement model, as in [Factor analysis](#cap-factorial): same tests, criteria and partial invariance.
2. **Final model** with the equalities of the chosen level (scalar by default) and the structural effects free in each group, except those marked as "Equal across groups".
3. **Comparison of the effects:** Wald test of the equality of each effect across groups, with Holm's correction, and joint test (all effects equal against free, χ² difference). The indirect effects of each group, with the difference from the first.

Each group has its diagram, and the tables have the Group column.

## Options

<!-- comet:opciones sem -->

## Results

- **Model diagram:** with the standardized (or unstandardized) coefficients and significance asterisks, and the *R*² of the mediators and endogenous variables.
- **Fit:** χ², df, *p*, CFI, TLI, RMSEA [90 % CI] and SRMR (corrected with robust estimators) and the unbiased SRMR with CI (Maydeu-Olivares, 2017); optionally, the traditional indices, AIC and BIC.
- **Measurement model:** loadings (*B*, *SE*, CI, *z*, *p* and standardized λ; the loading fixed to 1 has no *SE* or CI) and reliability (ω) of each latent variable, with the model-implied variance (it includes the error correlations) and the total variance of the latent variable.
- **Direct effects**, **explained variance** (*R*²) and **indirect and total effects**. Equal effects carry their letter ("(a)") and, in multigroup, those equal across groups carry "[=]".
- With categorical variables: **joint tests** of their effects (with three or more categories).
- With interactions: **conditional effects** at −1 SD, the mean and +1 SD of the moderator (or in each category, if it is categorical), conditional indirect effects and index of moderated mediation, and the simple slopes plot (optional).
- In multigroup: all the tables by group, the **measurement invariance** (if requested) and the **comparison of the effects** between groups.
- **APA report** (optional): a paragraph with the fit and the main effects, as in the other analyses.
- **Error correlations:** whenever there are any, with *B* (the covariance), *SE*, CI, *z*, *p* and *r* (the correlation). In the diagram, when the indicators are shown, their value is next to the arrow.
- Optional: covariances and residual variances, modification indices (those above the minimum, from largest to smallest) and the lavaan syntax.

### Example

Social support and age predict problem solving, which in turn predicts emotional well-being (with a direct effect of social support on well-being):

<!-- comet:resultado {"analysis": "sem", "options": {"items": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4", "bie_emo1", "bie_emo2", "bie_emo3", "bie_emo4"], "observed": ["edad"], "factors": [{"name": "Social support", "items": ["apo1", "apo2", "apo3", "apo4"]}, {"name": "Problem solving", "items": ["pro1", "pro2", "pro3", "pro4"]}, {"name": "Emotional well-being", "items": ["bie_emo1", "bie_emo2", "bie_emo3", "bie_emo4"]}], "exogenous": ["Social support", "edad"], "mediators": ["Problem solving"], "endogenous": ["Emotional well-being"], "paths": [{"from": "Social support", "to": "Problem solving"}, {"from": "edad", "to": "Problem solving"}, {"from": "Problem solving", "to": "Emotional well-being"}, {"from": "Social support", "to": "Emotional well-being"}], "boot": false, "estimate": "auto"}} -->

The indirect effect of social support on well-being through problem solving is the product of its two direct effects; in the example, with *SE* by the delta method (the default option).

With an interaction: age moderates the effect of prior anxiety on later anxiety (observed variables, mean-centered):

<!-- comet:resultado {"analysis": "sem", "options": {"observed": ["ansiedad_pre", "edad", "ansiedad_post"], "exogenous": ["ansiedad_pre", "edad"], "endogenous": ["ansiedad_post"], "paths": [{"from": "ansiedad_pre", "to": "ansiedad_post"}, {"from": "edad", "to": "ansiedad_post"}, {"from": ["ansiedad_pre", "edad"], "to": "ansiedad_post"}], "boot": false, "estimate": "auto"}} -->

The conditional effect is that of prior anxiety at three values of age (−1 SD, the mean and +1 SD); if the interaction is not significant, the three do not differ more than expected by chance.

With a categorical moderator: group (control or treatment) moderates only the effect of prior anxiety on later anxiety:

<!-- comet:resultado {"analysis": "sem", "options": {"observed": ["ansiedad_pre", "grupo", "ansiedad_post"], "exogenous": ["ansiedad_pre", "grupo"], "endogenous": ["ansiedad_post"], "paths": [{"from": "ansiedad_pre", "to": "ansiedad_post"}, {"from": "grupo", "to": "ansiedad_post"}, {"from": ["ansiedad_pre", "grupo"], "to": "ansiedad_post"}], "boot": false, "estimate": "auto"}} -->

The conditional effects table gives the effect of prior anxiety in each group; the coefficient of the interaction is their difference between treatment and control (the reference category).

## References

Hayduk, L. A., & Littvay, L. (2012). Should researchers use single indicators, best indicators, or multiple indicators in structural equation models? *BMC Medical Research Methodology, 12*, 159.

Hayes, A. F. (2015). An index and test of linear moderated mediation. *Multivariate Behavioral Research, 50*(1), 1–22.

Hayes, A. F., & Preacher, K. J. (2014). Statistical mediation analysis with a multicategorical independent variable. *British Journal of Mathematical and Statistical Psychology, 67*(3), 451–470.

Preacher, K. J., & Selig, J. P. (2012). Advantages of Monte Carlo confidence intervals for indirect effects. *Communication Methods and Measures, 6*(2), 77–98.

Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. *Journal of Statistical Software, 48*(2), 1–36.
