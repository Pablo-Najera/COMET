# Inter-rater agreement and test-retest reliability

The **Inter-rater agreement and test-retest reliability** analysis (Psychometrics menu) quantifies the agreement between raters who rate the same objects, or the stability of a measure over several occasions. Each variable is a rater (or an occasion) and each case, a rated object or person.

## Computation

- **Percentage agreement:** cases in which all raters agree.
- **Cohen's kappa** (1960) and weighted kappa (Cohen, 1968), with linear or quadratic weights. The CI uses the non-null standard error and *z* the null one of Fleiss et al. (1969), like SPSS and psych. With more than two raters, the kappa of each pair and their mean (Light, 1971).
- **Fleiss' kappa** (1971), with the standard error under the null of Fleiss et al. (1979).
- **Krippendorff's alpha** (2011), with the coincidence matrix; it accepts missing values and its metric depends on the measurement level of the ratings.
- **Intraclass correlation:** from the two-way ANOVA (objects × raters), in the form chosen from Shrout and Fleiss (1979) and McGraw and Wong (1996), with its CI like `psych::ICC()`. For test-retest reliability the two-way model, absolute agreement and single measures is usually used (Koo & Li, 2016).
- **Kendall's *W*** (1948), with correction for ties; its χ² is equivalent to Friedman's.

It has been validated against the irr and psych packages.

## Options

<!-- comet:opciones agreement -->

## Results

### Example: test-retest

Stability of anxiety between the end of the intervention and the follow-up, with the intraclass correlation:

<!-- comet:resultado {"analysis": "agreement", "options": {"raters": ["ansiedad_post", "ansiedad_seguimiento"], "level": "interval", "pct": false, "cohen": false, "icc": true}} -->

## References

Cohen, J. (1960). A coefficient of agreement for nominal scales. *Educational and Psychological Measurement, 20*(1), 37–46.

Cohen, J. (1968). Weighted kappa: Nominal scale agreement with provision for scaled disagreement or partial credit. *Psychological Bulletin, 70*(4), 213–220.

Fleiss, J. L. (1971). Measuring nominal scale agreement among many raters. *Psychological Bulletin, 76*(5), 378–382.

Kendall, M. G. (1948). *Rank correlation methods*. Griffin.

Koo, T. K., & Li, M. Y. (2016). A guideline of selecting and reporting intraclass correlation coefficients for reliability research. *Journal of Chiropractic Medicine, 15*(2), 155–163.

Krippendorff, K. (2011). *Computing Krippendorff's alpha-reliability*. Annenberg School for Communication, University of Pennsylvania.

Light, R. J. (1971). Measures of response agreement for qualitative data: Some generalizations and alternatives. *Psychological Bulletin, 76*(5), 365–377.

McGraw, K. O., & Wong, S. P. (1996). Forming inferences about some intraclass correlation coefficients. *Psychological Methods, 1*(1), 30–46.

Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: Uses in assessing rater reliability. *Psychological Bulletin, 86*(2), 420–428.
