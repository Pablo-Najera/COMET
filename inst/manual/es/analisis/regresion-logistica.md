# Regresión logística

El análisis **Regresión logística** (menú Regresión) modela una variable dependiente categórica. El tipo de modelo se deduce de la variable:

| Variable dependiente | Modelo |
|---|---|
| Dos categorías | Binaria: probabilidad de una categoría (el evento). |
| Ordinal con más de dos categorías | Ordinal de odds proporcionales (logit o probit). |
| Nominal con más de dos categorías | Multinomial: cada categoría frente a la de referencia. |

Los predictores, las interacciones y los bloques funcionan como en la [regresión lineal](#cap-regresion-lineal).

## Variables

- **Variable dependiente:** nominal u ordinal.
- **Predictores** (y bloques 2 y 3) e **Interacciones**, como en la regresión lineal. Los categóricos entran con codificación ficticia (codificación *dummy*).

## Cálculo

- **Binaria:** máxima verosimilitud, como `glm()` de R (familia binomial); *B*, *ET*, *z* de Wald y *p*. Se modela la probabilidad de la categoría que no es la de referencia (por defecto, la segunda).
- **Corrección de Firth (binaria, opcional):** máxima verosimilitud penalizada (Firth, 1993), que da estimaciones finitas con separación completa o casi completa y reduce el sesgo con muestras pequeñas o eventos raros (Heinze y Schemper, 2002). Con ella, el ajuste y los IC (por verosimilitud penalizada perfilada) usan la verosimilitud penalizada, como logistf.
- **Ordinal:** como `MASS::polr()`, con umbrales y pendientes; un *B* positivo indica categorías más altas.
- **Multinomial:** Newton-Raphson del logit multinomial, con los errores típicos de la información observada (como `nnet::multinom()`).
- **Intervalos de confianza de *B* y OR:** por verosimilitud perfilada por defecto (Venzon y Moolgavkar, 1988), como `confint()` de R; no suponen que *B* se distribuya normalmente y se comportan mejor con muestras pequeñas o efectos grandes. Wald, como opción.
- **Prueba del modelo:** χ² de razón de verosimilitudes frente al modelo nulo y, entre bloques, diferencia de −2LL.
- **Pseudo-*R*²:** McFadden, Cox-Snell, Nagelkerke y Tjur (binaria), como el paquete performance.
- **Ajuste:** Hosmer-Lemeshow con deciles de probabilidad y le Cessie-van Houwelingen (residuos sin agrupar; Hosmer et al., 1997), que no depende de cómo se formen los grupos.
- **Colinealidad:** en la binaria y la ordinal, el VIF se calcula con las covarianzas de los coeficientes del modelo (Fox y Monette, 1992), como `car::vif()`: indica cuánto aumenta la colinealidad la varianza de cada coeficiente en ese modelo. Como opción, y siempre en la multinomial, se calcula solo entre los predictores, como en la regresión lineal.
- **Odds proporcionales:** prueba de Brant (1990), ómnibus y por predictor (solo con el enlace logit).
- **Clasificación:** tabla de clasificación (en la binaria, con el punto de corte elegido; en las demás, la categoría más probable) y área bajo la curva ROC con el error típico de DeLong et al. (1988).

## Opciones

<!-- comet:opciones logreg -->

## Resultados

### Ejemplo: binaria

¿Qué predice pertenecer al grupo de tratamiento? (Ejemplo ilustrativo: en los datos, el grupo es una condición asignada.) Con `grupo` como variable dependiente y `ansiedad_pre` y `edad` como predictores:

<!-- comet:resultado {"analysis": "logreg", "options": {"dv": "grupo", "block1": ["ansiedad_pre", "edad"]}} -->

La OR de un predictor cuantitativo es el factor por el que se multiplican las odds del evento por cada unidad más del predictor; un IC que incluye el 1 es compatible con la ausencia de efecto.

## Referencias

Brant, R. (1990). Assessing proportionality in the proportional odds model for ordinal logistic regression. *Biometrics, 46*(4), 1171–1178.

DeLong, E. R., DeLong, D. M. y Clarke-Pearson, D. L. (1988). Comparing the areas under two or more correlated receiver operating characteristic curves: A nonparametric approach. *Biometrics, 44*(3), 837–845.

Firth, D. (1993). Bias reduction of maximum likelihood estimates. *Biometrika, 80*(1), 27–38.

Fox, J. y Monette, G. (1992). Generalized collinearity diagnostics. *Journal of the American Statistical Association, 87*(417), 178–183.

Heinze, G. y Schemper, M. (2002). A solution to the problem of separation in logistic regression. *Statistics in Medicine, 21*(16), 2409–2419.

Hosmer, D. W., Hosmer, T., le Cessie, S. y Lemeshow, S. (1997). A comparison of goodness-of-fit tests for the logistic regression model. *Statistics in Medicine, 16*(9), 965–980.

Hosmer, D. W. y Lemeshow, S. (1980). Goodness of fit tests for the multiple logistic regression model. *Communications in Statistics: Theory and Methods, 9*(10), 1043–1069.

Nagelkerke, N. J. D. (1991). A note on a general definition of the coefficient of determination. *Biometrika, 78*(3), 691–692.

Venzon, D. J. y Moolgavkar, S. H. (1988). A method for computing profile-likelihood-based confidence intervals. *Journal of the Royal Statistical Society: Series C, 37*(1), 87–94.
