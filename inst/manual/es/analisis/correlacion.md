# Correlación

El análisis **Correlación** (menú Regresión) calcula la matriz de correlaciones de varias variables con los coeficientes de Pearson, Spearman, tau-b de Kendall y policórico (con sus variantes tetracórica, poliserial y biserial), correlaciones parciales y la comparación de correlaciones entre grupos o en la misma muestra.

## Variables

- **Variables:** continuas, ordinales (con sus códigos) o nominales dicotómicas.
- **Controlar por (correlaciones parciales):** variables cuya influencia se elimina de todas las correlaciones.
- **Comparar las correlaciones entre los grupos de:** variable nominal u ordinal; contrasta si cada correlación de Pearson es igual en todos los grupos.

## Cálculo

- **Pearson:** como `cor.test()` de R, con *p* de la *t* de Student.
- **Spearman y Kendall:** sus *p* son de permutación (exactos con muestras muy pequeñas y, si no, de Monte Carlo), válidos con empates; el *p* asintótico de `cor.test()` se puede añadir en otra columna.
- **Intervalos de confianza:** por la transformación de Fisher, con el error típico de cada coeficiente (Bonett y Wright, 2000): 1/√(*n* − 3) en Pearson, √((1 + *r*²/2)/(*n* − 3)) en Spearman y √(0,437/(*n* − 4)) en Kendall, restando además el número de variables controladas.
- **Parciales:** correlación de los residuos de cada variable sobre las de control (en Spearman, sobre los rangos); su *p* usa la *t* con *gl* = *n* − 2 − *k*. Kendall no se calcula como parcial.
- **Policórica y tetracórica:** estimación en dos pasos, como `psych::polychoric()`: los umbrales a partir de las proporciones marginales y la correlación por máxima verosimilitud dados los umbrales. Con una variable cuantitativa, **poliserial** (con ordinal) y **biserial** (con dicotómica), con el estimador de Olsson, Drasgow y Dorans (1982). No tienen *p* ni IC.
- **Corrección por comparaciones múltiples:** por defecto, ninguna (como SPSS y jamovi). Benjamini-Hochberg, Benjamini-Yekutieli, Holm o Bonferroni se aplican a todas las correlaciones de cada coeficiente, y la columna lo indica (p. ej., «*p* (BH)»); los intervalos de confianza no se corrigen.
- **Comparación de correlaciones (Pearson):** entre grupos independientes, *z* de Fisher con dos grupos y χ² de homogeneidad con más; en la misma muestra, *t* de Williams si las dos correlaciones comparten una variable y *Z* de Steiger (1980) si no, como `psych::r.test()`.
- **Supuestos:** Shapiro-Wilk de cada variable y normalidad multivariante de Mardia (asimetría χ² y curtosis *z*, con los casos completos), como `psych::mardia()`.

## Opciones

<!-- comet:opciones correlation -->

## Resultados

### Ejemplo

Correlaciones entre las tres medidas de ansiedad y la edad, con Pearson y Spearman y el mapa de calor:

<!-- comet:resultado {"analysis": "correlation", "options": {"vars": ["ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento", "edad"], "spearman": true, "plot_heatmap": true}} -->

En la matriz APA, las variables se numeran y cada casilla del triángulo inferior da el coeficiente, su *p* y su intervalo de confianza. Con *Lista de pares*, cada correlación es una fila.

## Referencias

Benjamini, Y. y Hochberg, Y. (1995). Controlling the false discovery rate: A practical and powerful approach to multiple testing. *Journal of the Royal Statistical Society: Series B, 57*(1), 289–300.

Bonett, D. G. y Wright, T. A. (2000). Sample size requirements for estimating Pearson, Kendall and Spearman correlations. *Psychometrika, 65*(1), 23–28.

Mardia, K. V. (1970). Measures of multivariate skewness and kurtosis with applications. *Biometrika, 57*(3), 519–530.

Olsson, U., Drasgow, F. y Dorans, N. J. (1982). The polyserial correlation coefficient. *Psychometrika, 47*(3), 337–347.

Steiger, J. H. (1980). Tests for comparing elements of a correlation matrix. *Psychological Bulletin, 87*(2), 245–251.
