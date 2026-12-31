# MANOVA

El análisis **MANOVA** (menú ANOVA) contrasta el efecto de factores entre-sujetos sobre varias variables dependientes a la vez, con o sin covariables (MANCOVA). Si las variables dependientes se miden en varias condiciones intra-sujetos, hace el **MANOVA doblemente multivariado**, como el de medidas repetidas de SPSS.

Comparte con el [ANOVA](#cap-anova) la notación de los diseños, las medias marginales estimadas, las comparaciones múltiples y los gráficos, que se aplican a cada variable dependiente.

## Variables

- **Variables dependientes:** al menos dos variables continuas. Con factores intra, una columna por cada variable dependiente y cada nivel: primero todas las de la primera variable dependiente, luego las de la segunda, etc.
- **Factores intra-sujetos (opcional):** como en el ANOVA, por ejemplo `tiempo(pre, post)`.
- **Nombres de las VD (con factores intra):** los nombres de las variables dependientes, separados por punto y coma y en el orden de las columnas.
- **Factores entre-sujetos** y **Covariables**, como en el ANOVA.

## Cálculo

- **Modelo:** el mismo modelo lineal multivariante del ANOVA, con una matriz de hipótesis por efecto. En el diseño doblemente multivariado, los efectos entre-sujetos usan la media de las celdas de cada variable dependiente y los efectos intra, los contrastes de cada una.
- **Contrastes multivariados:** traza de Pillai y lambda de Wilks (por defecto), traza de Hotelling-Lawley y raíz mayor de Roy, con las aproximaciones *F* de `summary.manova()` de R. Pillai es la más robusta ante la falta de homogeneidad de las matrices de covarianzas (Olson, 1974).
- **Tamaños del efecto:** ω²~p~ multivariado (por defecto) y η²~p~, a partir de la *F* aproximada de cada contraste, con IC por la *F* no centrada. η² sobrestima el efecto, y más cuantas más variables dependientes y menos casos haya; ω² lo corrige (Kim y Olejnik, 2005).
- **Supuestos:** *M* de Box (igualdad de las matrices de covarianzas), Levene de cada variable dependiente (con covariables, de sus residuos), normalidad multivariante de los residuos (Mardia), Shapiro-Wilk de cada variable dependiente, correlaciones entre las variables dependientes y homogeneidad de pendientes con covariables.
- **Análisis de seguimiento:** el ANOVA de cada variable dependiente, con sus *p* corregidos (Holm por defecto), y el análisis discriminante descriptivo de cada efecto: autovalores, correlaciones canónicas, reducción de dimensiones de Bartlett, coeficientes estandarizados, de estructura y centroides (Huberty y Morris, 1989).
- **Comparaciones post hoc:** multivariadas por parejas (*T*² de Hotelling sobre las medias marginales, con *F* exacta y corrección de Holm) y, en cada variable dependiente, las comparaciones del ANOVA.

## Opciones

<!-- comet:opciones manova -->

## Resultados

### Ejemplo

¿Difieren los grupos en las tres medidas de ansiedad consideradas conjuntamente? Con las tres medidas como variables dependientes y `grupo` como factor entre-sujetos:

<!-- comet:resultado {"analysis": "manova", "options": {"dv": ["ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"], "between": ["grupo"]}} -->

Primero se leen los contrastes multivariados; si el efecto es claro, los ANOVA de cada variable dependiente y el análisis discriminante indican en qué variables, y en qué combinación de ellas, se diferencian los grupos.

## Referencias

Box, G. E. P. (1949). A general distribution theory for a class of likelihood criteria. *Biometrika, 36*(3–4), 317–346.

Huberty, C. J. y Morris, J. D. (1989). Multivariate analysis versus multiple univariate analyses. *Psychological Bulletin, 105*(2), 302–308.

Kim, S. y Olejnik, S. (2005). Bias and precision of measures of association for a fixed-effect multivariate analysis of variance model. *Multivariate Behavioral Research, 40*(4), 401–421.

Mardia, K. V. (1970). Measures of multivariate skewness and kurtosis with applications. *Biometrika, 57*(3), 519–530.

Olson, C. L. (1974). Comparative robustness of six tests in multivariate analysis of variance. *Journal of the American Statistical Association, 69*(348), 894–908.

Pillai, K. C. S. (1955). Some new test criteria in multivariate analysis. *The Annals of Mathematical Statistics, 26*(1), 117–121.
