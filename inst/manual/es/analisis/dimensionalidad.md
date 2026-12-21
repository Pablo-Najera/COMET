# Análisis de la dimensionalidad

El análisis **Análisis de la dimensionalidad** (menú Psicometría) estima el número de dimensiones (factores) de un conjunto de ítems con varios métodos a la vez y los resume en una tabla, con el detalle de cada método si se pide. No incluye el criterio de Kaiser (autovalores mayores que 1), que sobrestima sistemáticamente el número de factores.

## Variables

- **Ítems:** variables continuas u ordinales.
- **Correlaciones:** automáticas (policóricas si todos los ítems tienen 7 categorías o menos; si no, Pearson), Pearson o policóricas.

## Métodos

Todos están programados en COMET y se han comparado con los paquetes psych, EFAtools y EGAnet.

| Método | Qué hace | Por defecto |
|---|---|---|
| Análisis paralelo (Horn, 1965) | Retiene las dimensiones cuyos autovalores superan los de datos sin estructura (por defecto, la media de los autovalores de datos permutados con correlaciones policóricas, que recupera mejor el número de factores con ítems ordinales [Garrido, Abad y Ponsoda, 2013], y el percentil 95 con Pearson; 500 réplicas con correlaciones de Pearson y 100 con policóricas, número que aparece en la caja *Réplicas* y que se puede cambiar). Con componentes o con factores (matriz reducida con las correlaciones múltiples al cuadrado en la diagonal). | Sí |
| MAP de Velicer (1976) | Elige el número de componentes que minimiza la media de las correlaciones parciales al cuadrado (y a la cuarta potencia, Velicer, Eaton y Fava, 2000). | Sí |
| Empirical Kaiser criterion (Braeken y van Assen, 2017) | Compara cada autovalor con un umbral que depende del tamaño de la muestra y de los autovalores anteriores. | Sí |
| Hull (Lorenzo-Seva, Timmerman y Kiers, 2011) | Busca el mejor equilibrio entre ajuste (CAF con ULS o CFI con ML) y grados de libertad. | Sí |
| Comparison data (Ruscio y Roche, 2012) | Compara los autovalores con los de poblaciones simuladas con 1, 2, 3… factores (siempre con Pearson). | No |
| NEST (Achim, 2017) | Contrasta secuencialmente cada número de factores con muestras simuladas del modelo. | No |
| EGA (Golino y Epskamp, 2017) | Estima una red de correlaciones parciales regularizadas (lazo gráfico con EBIC) y cuenta sus comunidades (walktrap o Louvain). | Sí |
| bootEGA (Christensen y Golino, 2021) | Repite EGA en muestras simuladas o remuestreadas: da la distribución del número de dimensiones y la estabilidad de cada ítem. | No |

Los métodos con simulación usan una semilla fija (1234), configurable, de modo que los resultados se pueden reproducir; el estado aleatorio de R se restaura al terminar.

## Opciones

<!-- comet:opciones dimensionality -->

## Resultados

### Ejemplo

El cuestionario de afrontamiento (`apo1`–`evi4`), que tiene tres factores, con correlaciones de Pearson:

<!-- comet:resultado {"analysis": "dimensionality", "options": {"items": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4", "evi1", "evi2", "evi3", "evi4"], "cor_type": "pearson"}} -->

La tabla de resumen da el número de dimensiones que propone cada método. Cuando los métodos discrepan, conviene contrastar las soluciones candidatas con el [análisis factorial](#cap-factorial) y valorar su interpretabilidad.

## Referencias

Achim, A. (2017). Testing the number of required dimensions in exploratory factor analysis. *The Quantitative Methods for Psychology, 13*(1), 64–74.

Braeken, J. y van Assen, M. A. L. M. (2017). An empirical Kaiser criterion. *Psychological Methods, 22*(3), 450–466.

Christensen, A. P. y Golino, H. (2021). Estimating the stability of psychological dimensions via bootstrap exploratory graph analysis. *Psych, 3*(3), 479–500.

Garrido, L. E., Abad, F. J. y Ponsoda, V. (2013). A new look at Horn's parallel analysis with ordinal variables. *Psychological Methods, 18*(4), 454–474.

Golino, H. F. y Epskamp, S. (2017). Exploratory graph analysis: A new approach for estimating the number of dimensions in psychological research. *PLOS ONE, 12*(6), e0174035.

Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis. *Psychometrika, 30*(2), 179–185.

Lorenzo-Seva, U., Timmerman, M. E. y Kiers, H. A. L. (2011). The Hull method for selecting the number of common factors. *Multivariate Behavioral Research, 46*(2), 340–364.

Ruscio, J. y Roche, B. (2012). Determining the number of factors to retain in an exploratory factor analysis using comparison data of known factorial structure. *Psychological Assessment, 24*(2), 282–292.

Velicer, W. F. (1976). Determining the number of components from the matrix of partial correlations. *Psychometrika, 41*(3), 321–327.

Velicer, W. F., Eaton, C. A. y Fava, J. L. (2000). Construct explication through factor or component analysis. En R. D. Goffin y E. Helmes (Eds.), *Problems and solutions in human assessment* (pp. 41–71). Kluwer.
