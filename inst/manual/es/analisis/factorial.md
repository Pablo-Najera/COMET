# Análisis factorial

El análisis **Análisis factorial** (menú Psicometría) estima modelos de factores comunes con lavaan. Un único análisis reúne cuatro tipos, que comparten la entrada, los estimadores y la salida:

| Tipo | Qué hace |
|---|---|
| **AFE** (exploratorio) | Todas las cargas libres; la solución se rota. |
| **AFC** (confirmatorio) | Cada ítem carga solo en los factores que se indican. |
| **AFR** (regularizado) | Las cargas principales son libres y las cruzadas se penalizan: de poca penalización (cerca del AFE) a mucha (el AFC). |
| **AFEC** (exploratorio-confirmatorio) | Se estima un AFE, se fijan en 0 las cargas que no son relevantes y se estima el AFC resultante. |

Además, la **estructura** de los factores puede ser de factores correlacionados, **bifactor** o de **segundo orden**, y el AFC puede contrastar la **invarianza de medida** entre grupos o entre ocasiones.

## Variables y modelo

- **Ítems:** variables continuas u ordinales.
- **Grupos (invarianza de medida):** variable de grupos para la invarianza entre grupos; aparece al elegirla.
- **Factores y sus ítems:** en el AFC y el AFR, el modelo (cada factor con sus ítems); con rotación target, la matriz objetivo. El botón *Añadir factor* añade una fila.
- **Sintaxis de lavaan (opcional):** si se escribe, sustituye a los factores definidos; se aplica al salir del cuadro o con Ctrl + Intro.

## Cálculo

### Estimación

- **Estimadores:** ML, MLR, ULS, ULSM, ULSMV, WLS, WLSM y WLSMV. En automático, ML con ítems cuantitativos y ULSMV (correlaciones policóricas con correcciones robustas) si alguno es ordinal.
- **Valores perdidos:** exclusión por casos o máxima verosimilitud con información completa (ML y MLR).
- **AFE:** bloques `efa()` de lavaan, con la rotación de GPArotation: oblimin (cuartimín) por defecto, geomín, promax o target (parcialmente especificada: libre donde el ítem pertenece al factor, 0 en el resto), y las ortogonales varimax, cuartimax, geomín y target. Los factores se orientan para que la mayoría de sus cargas sean positivas.
- **AFR:** penalización lazo o MCP de las cargas cruzadas (Jacobucci et al., 2016; Huang et al., 2017; Scharf y Nestler, 2019), estimada con un algoritmo de tipo Newton como el paquete lslx. La penalización se elige por BIC o con un deslizador: 0, la menor penalización (cerca del AFE); 100, todas las cargas cruzadas en 0 (el AFC).
- **AFEC:** las cargas relevantes se eligen por su aporte a la *R*² del ítem (con la proporción mínima de comunalidad φ elegida por BIC) o por su significación (nominal o con Bonferroni); cada ítem conserva siempre su carga mayor.
- **AFEC con división de la muestra:** en lugar de hacer el AFE y el AFC con los mismos datos (lo que da un ajuste optimista), se divide la muestra al azar: el AFE y la elección de las cargas se hacen en una parte y el AFC, en la otra. Se repite al menos 100 veces. En cada réplica, los factores se alinean con los de la muestra completa (congruencia de Tucker) para que no cambien de orden ni de signo. Los resultados son la proporción de réplicas en que se retiene cada carga, cuántas reproducen la estructura de la muestra completa, el ajuste del AFC en la otra parte (mediana y percentiles 2.5 y 97.5) y un gráfico de las cargas en las réplicas. Con la regla de *R*² y φ por BIC, cada réplica estima muchos AFC y puede tardar unos minutos.

### Ajuste

χ² (escalado con los estimadores robustos), *gl*, *p*, CFI, TLI, RMSEA con IC del 90 % y SRMR, en sus versiones robustas cuando lavaan las da. Por defecto, también el SRMR insesgado con IC y su contraste de ajuste aproximado (Maydeu-Olivares, 2017). Opcionalmente: los índices tradicionales (GFI, AGFI, NFI, IFI, RFI, PNFI, PGFI), AIC y BIC, las correlaciones residuales (resaltando las mayores que .10; Kline, 2016) y los índices de modificación.

En el AFE con ML, el χ² lleva la **corrección de Bartlett** (1951), que evita rechazar el modelo más de lo debido con muestras pequeñas; se aplica también a CFI, TLI y RMSEA, y se puede desactivar. Con estimadores robustos, CFI, TLI y RMSEA son los **robustos**, que estiman el valor de la población (Savalei, 2021); los escalados, que suelen parecer mejores con ítems ordinales, son una opción.

### Bifactor y segundo orden

- **Bifactor:** factores generales y específicos, ortogonales. En el AFC, el modelo completo; en el AFE, la solución bifactor exploratoria con SLiD (por defecto; García-Garzón, Abad y Garrido, 2019), Schmid-Leiman (1957) o el bi-cuartimín de Jennrich y Bentler (2011), con varios arranques aleatorios.
- **Segundo orden:** los factores de primer orden dependen de uno o varios factores de segundo orden (con dos factores de primer orden, sus cargas se igualan para identificar el modelo).
- **Índices bifactor** (Rodríguez, Reise y Haviland, 2016): ω~h~, ω~s~, ECV, PUC, *H* y FDI², I-ECV de cada ítem y el sesgo de las cargas de un modelo unidimensional (ARPB). La opción *Comparar con las otras estructuras* ajusta también el modelo unidimensional, el de factores correlacionados y el de segundo orden.

### Invarianza de medida

Con el AFC, entre grupos o longitudinal (los mismos ítems en varias ocasiones), con `semTools::measEq.syntax()`. Los pasos (configural, métrica, escalar y, opcionalmente, estricta) añaden igualdades al anterior y se comparan con la prueba de razón de verosimilitudes y con los criterios de Chen (2007) o de Cheung y Rensvold (2002). Se pueden liberar parámetros (invarianza parcial), ver las pruebas de puntuación de los que más mejoran el ajuste, las medias y varianzas latentes y el tamaño del efecto de la no invarianza dMACS (Nye y Drasgow, 2011).

### Fiabilidad y puntuaciones

- **α** y **ω** (McDonald, 1999) de cada factor, con la solución sin estandarizar y las covarianzas entre errores, como `semTools::compRelSEM()`, y de la puntuación total.
- ***H*** de Hancock y Mueller (2001) y **FDI²** (fiabilidad de las puntuaciones factoriales por regresión; coincide con ORION), con **SR** y **EPTD** (Ferrando y Lorenzo-Seva, 2018).
- **Valor añadido de las subpuntuaciones** (Haberman, 2008).
- **Adecuación de los datos:** KMO y prueba de Bartlett, como psych.

## Opciones

<!-- comet:opciones factor -->

## Resultados

### Ejemplo: AFE

El cuestionario de afrontamiento con tres factores y rotación oblimin:

<!-- comet:resultado {"analysis": "factor", "options": {"items": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4", "evi1", "evi2", "evi3", "evi4"], "n_factors": 3, "estimator": "ML"}} -->

La matriz de cargas muestra el patrón (cargas de cada ítem en cada factor), coloreadas por defecto según su magnitud, y la comunalidad *h*²; las correlaciones entre factores indican si la rotación oblicua estaba justificada. La tabla de varianza explicada da, para cada factor, la suma de sus cargas al cuadrado, su porcentaje y el porcentaje acumulado; con factores correlacionados, la suma de cada factor es diag(ΦΛ′Λ), como en psych y jamovi, que reparte la varianza que comparten los factores, de modo que el acumulado llega a la varianza común total (la comunalidad media).

### Ejemplo: AFC bifactor

La escala de bienestar, con un factor general y tres específicos:

<!-- comet:resultado {"analysis": "factor", "options": {"items": ["bie_emo1", "bie_emo2", "bie_emo3", "bie_emo4", "bie_soc1", "bie_soc2", "bie_soc3", "bie_soc4", "bie_psi1", "bie_psi2", "bie_psi3", "bie_psi4"], "model": "cfa", "structure": "bifactor", "estimator": "ML", "factors": [{"name": "Emocional", "items": ["bie_emo1", "bie_emo2", "bie_emo3", "bie_emo4"]}, {"name": "Social", "items": ["bie_soc1", "bie_soc2", "bie_soc3", "bie_soc4"]}, {"name": "Psicológico", "items": ["bie_psi1", "bie_psi2", "bie_psi3", "bie_psi4"]}]}} -->

Los índices bifactor resumen cuánto de la varianza común explica el factor general (ECV) y cuán fiables son la puntuación total (ω~h~) y las de los específicos una vez descontado el general (ω~s~).

## Referencias

Bartlett, M. S. (1951). The effect of standardization on a χ² approximation in factor analysis. *Biometrika, 38*(3–4), 337–344.

Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of measurement invariance. *Structural Equation Modeling, 14*(3), 464–504.

Cheung, G. W. y Rensvold, R. B. (2002). Evaluating goodness-of-fit indexes for testing measurement invariance. *Structural Equation Modeling, 9*(2), 233–255.

Ferrando, P. J. y Lorenzo-Seva, U. (2018). Assessing the quality and appropriateness of factor solutions and factor score estimates in exploratory item factor analysis. *Educational and Psychological Measurement, 78*(5), 762–780.

García-Garzón, E., Abad, F. J. y Garrido, L. E. (2019). Searching for G: A new evaluation of SLi-D as an exploratory bifactor method. *Methodology, 15*(2), 45–56.

Haberman, S. J. (2008). When can subscores have value? *Journal of Educational and Behavioral Statistics, 33*(2), 204–229.

Hancock, G. R. y Mueller, R. O. (2001). Rethinking construct reliability within latent variable systems. En R. Cudeck, S. du Toit y D. Sörbom (Eds.), *Structural equation modeling: Present and future* (pp. 195–216). Scientific Software International.

Huang, P.-H., Chen, H. y Weng, L.-J. (2017). A penalized likelihood method for structural equation modeling. *Psychometrika, 82*(2), 329–354.

Jacobucci, R., Grimm, K. J. y McArdle, J. J. (2016). Regularized structural equation modeling. *Structural Equation Modeling, 23*(4), 555–566.

Jennrich, R. I. y Bentler, P. M. (2011). Exploratory bi-factor analysis. *Psychometrika, 76*(4), 537–549.

Kline, R. B. (2016). *Principles and practice of structural equation modeling* (4.ª ed.). Guilford.

Maydeu-Olivares, A. (2017). Assessing the size of model misfit in structural equation models. *Psychometrika, 82*(3), 533–558.

McDonald, R. P. (1999). *Test theory: A unified treatment*. Lawrence Erlbaum.

Nye, C. D. y Drasgow, F. (2011). Effect size indices for analyses of measurement equivalence. *Journal of Applied Psychology, 96*(5), 966–980.

Rodríguez, A., Reise, S. P. y Haviland, M. G. (2016). Evaluating bifactor models: Calculating and interpreting statistical indices. *Psychological Methods, 21*(2), 137–150.

Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. *Journal of Statistical Software, 48*(2), 1–36.

Savalei, V. (2021). Improving fit indices in structural equation modeling with categorical data. *Multivariate Behavioral Research, 56*(3), 390–407.

Scharf, F. y Nestler, S. (2019). Should regularization replace simple structure rotation in exploratory factor analysis? *Structural Equation Modeling, 26*(4), 576–590.

Schmid, J. y Leiman, J. M. (1957). The development of hierarchical factor solutions. *Psychometrika, 22*(1), 53–61.
