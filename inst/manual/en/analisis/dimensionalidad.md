# Dimensionality analysis

The **Dimensionality analysis** (Psychometrics menu) estimates the number of dimensions (factors) of a set of items with several methods at once and summarizes them in a table, with the detail of each method if requested. It does not include the Kaiser criterion (eigenvalues greater than 1), which systematically overestimates the number of factors.

## Variables

- **Items:** continuous or ordinal variables.
- **Correlations:** automatic (polychoric if all items have 7 categories or fewer; otherwise, Pearson), Pearson or polychoric.

## Methods

All of them are programmed in COMET and have been compared with the psych, EFAtools and EGAnet packages.

| Method | What it does | By default |
|---|---|---|
| Parallel analysis (Horn, 1965) | Retains the dimensions whose eigenvalues exceed those of data without structure (by default, the mean of the eigenvalues of permuted data with polychoric correlations, which recovers the number of factors better with ordinal items [Garrido, Abad & Ponsoda, 2013], and the 95th percentile with Pearson; 500 replications with Pearson correlations and 100 with polychoric ones, a number shown in the *Replications* box that can be changed). With components or with factors (reduced matrix with the squared multiple correlations on the diagonal). | Yes |
| Velicer's MAP (1976) | Chooses the number of components that minimizes the mean of the squared partial correlations (and to the fourth power, Velicer et al., 2000). | Yes |
| Empirical Kaiser criterion (Braeken & van Assen, 2017) | Compares each eigenvalue with a threshold that depends on the sample size and on the previous eigenvalues. | Yes |
| Hull (Lorenzo-Seva et al., 2011) | Looks for the best balance between fit (CAF with ULS or CFI with ML) and degrees of freedom. | Yes |
| Comparison data (Ruscio & Roche, 2012) | Compares the eigenvalues with those of populations simulated with 1, 2, 3… factors (always with Pearson). | No |
| NEST (Achim, 2017) | Sequentially tests each number of factors with samples simulated from the model. | No |
| EGA (Golino & Epskamp, 2017) | Estimates a network of regularized partial correlations (graphical lasso with EBIC) and counts its communities (walktrap or Louvain). | Yes |
| bootEGA (Christensen & Golino, 2021) | Repeats EGA in simulated or resampled samples: gives the distribution of the number of dimensions and the stability of each item. | No |

Methods with simulation use a fixed seed (1234), which can be changed, so that the results can be reproduced; R's random state is restored at the end.

## Options

<!-- comet:opciones dimensionality -->

## Results

### Example

The coping questionnaire (`apo1`–`evi4`), which has three factors, with Pearson correlations:

<!-- comet:resultado {"analysis": "dimensionality", "options": {"items": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4", "evi1", "evi2", "evi3", "evi4"], "cor_type": "pearson"}} -->

The summary table gives the number of dimensions suggested by each method. When the methods disagree, it is advisable to compare the candidate solutions with [factor analysis](#cap-factorial) and judge their interpretability.

## References

Achim, A. (2017). Testing the number of required dimensions in exploratory factor analysis. *The Quantitative Methods for Psychology, 13*(1), 64–74.

Braeken, J., & van Assen, M. A. L. M. (2017). An empirical Kaiser criterion. *Psychological Methods, 22*(3), 450–466.

Christensen, A. P., & Golino, H. (2021). Estimating the stability of psychological dimensions via bootstrap exploratory graph analysis. *Psych, 3*(3), 479–500.

Garrido, L. E., Abad, F. J., & Ponsoda, V. (2013). A new look at Horn's parallel analysis with ordinal variables. *Psychological Methods, 18*(4), 454–474.

Golino, H. F., & Epskamp, S. (2017). Exploratory graph analysis: A new approach for estimating the number of dimensions in psychological research. *PLOS ONE, 12*(6), e0174035.

Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis. *Psychometrika, 30*(2), 179–185.

Lorenzo-Seva, U., Timmerman, M. E., & Kiers, H. A. L. (2011). The Hull method for selecting the number of common factors. *Multivariate Behavioral Research, 46*(2), 340–364.

Ruscio, J., & Roche, B. (2012). Determining the number of factors to retain in an exploratory factor analysis using comparison data of known factorial structure. *Psychological Assessment, 24*(2), 282–292.

Velicer, W. F. (1976). Determining the number of components from the matrix of partial correlations. *Psychometrika, 41*(3), 321–327.

Velicer, W. F., Eaton, C. A., & Fava, J. L. (2000). Construct explication through factor or component analysis. In R. D. Goffin & E. Helmes (Eds.), *Problems and solutions in human assessment* (pp. 41–71). Kluwer.
