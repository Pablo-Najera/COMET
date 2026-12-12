# Acuerdo entre jueces y fiabilidad test-retest

El análisis **Acuerdo entre jueces y fiabilidad test-retest** (menú Psicometría) cuantifica el acuerdo entre jueces que califican los mismos objetos, o la estabilidad de una medida en varias ocasiones. Cada variable es un juez (o una ocasión) y cada caso, un objeto o persona calificada.

## Cálculo

- **Porcentaje de acuerdo:** casos en los que todos los jueces coinciden.
- **Kappa de Cohen** (1960) y ponderada (Cohen, 1968), con pesos lineales o cuadráticos. El IC usa el error típico no nulo y *z* el nulo de Fleiss, Cohen y Everitt (1969), como SPSS y psych. Con más de dos jueces, la kappa de cada pareja y su media (Light, 1971).
- **Kappa de Fleiss** (1971), con el error típico bajo la nula de Fleiss, Nee y Landis (1979).
- **Alfa de Krippendorff** (2011), con la matriz de coincidencias; admite valores perdidos y su métrica depende del nivel de medida de las calificaciones.
- **Correlación intraclase:** del ANOVA de dos factores (objetos × jueces), en la forma elegida de Shrout y Fleiss (1979) y McGraw y Wong (1996), con su IC como `psych::ICC()`. Para la fiabilidad test-retest suele usarse el modelo de dos factores, acuerdo absoluto y medidas individuales (Koo y Li, 2016).
- ***W* de Kendall** (1948), con corrección por empates; su χ² equivale a la de Friedman.

Se ha validado contra los paquetes irr y psych.

## Opciones

<!-- comet:opciones agreement -->

## Resultados

### Ejemplo: test-retest

Estabilidad de la ansiedad entre el final de la intervención y el seguimiento, con la correlación intraclase:

<!-- comet:resultado {"analysis": "agreement", "options": {"raters": ["ansiedad_post", "ansiedad_seguimiento"], "level": "interval", "pct": false, "cohen": false, "icc": true}} -->

## Referencias

Cohen, J. (1960). A coefficient of agreement for nominal scales. *Educational and Psychological Measurement, 20*(1), 37–46.

Cohen, J. (1968). Weighted kappa: Nominal scale agreement with provision for scaled disagreement or partial credit. *Psychological Bulletin, 70*(4), 213–220.

Fleiss, J. L. (1971). Measuring nominal scale agreement among many raters. *Psychological Bulletin, 76*(5), 378–382.

Kendall, M. G. (1948). *Rank correlation methods*. Griffin.

Koo, T. K. y Li, M. Y. (2016). A guideline of selecting and reporting intraclass correlation coefficients for reliability research. *Journal of Chiropractic Medicine, 15*(2), 155–163.

Krippendorff, K. (2011). *Computing Krippendorff's alpha-reliability*. Annenberg School for Communication, University of Pennsylvania.

Light, R. J. (1971). Measures of response agreement for qualitative data: Some generalizations and alternatives. *Psychological Bulletin, 76*(5), 365–377.

McGraw, K. O. y Wong, S. P. (1996). Forming inferences about some intraclass correlation coefficients. *Psychological Methods, 1*(1), 30–46.

Shrout, P. E. y Fleiss, J. L. (1979). Intraclass correlations: Uses in assessing rater reliability. *Psychological Bulletin, 86*(2), 420–428.
