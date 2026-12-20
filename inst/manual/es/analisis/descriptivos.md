# Descriptivos

El análisis **Descriptivos** (menú Descriptivos) resume variables continuas, ordinales y nominales: tamaño, tendencia central, dispersión, posición y forma, con tablas de frecuencias, pruebas de normalidad, casos extremos y gráficos. Puede separar los resultados por una o varias variables de agrupación y guardar las puntuaciones típicas.

## Variables

- **Variables:** cualquier variable continua, ordinal o nominal. Cada nivel de medida recibe los estadísticos que le corresponden (véase *Cálculo*).
- **Separar por:** variables nominales u ordinales. Con varias, se cruzan sus categorías (por ejemplo, grupo × sexo). La opción *Añadir el total* añade además la fila sin separar.

## Cálculo

- **Continuas:** todos los estadísticos. La varianza y la *DT* usan *n* − 1. El coeficiente de variación es *DT* / |*M*| × 100. El intervalo de confianza de la media se basa en la distribución *t*.
- **Ordinales:** mediana, cuartiles, percentiles, mínimo, máximo y moda, calculados sobre el orden de las categorías (la categoría en la que se alcanza la proporción acumulada) y mostrados con su etiqueta.
- **Nominales:** *N*, perdidos y moda; siempre tienen tabla de frecuencias.
- **Moda:** si hay varias, se muestra la menor, con una nota.
- **Media recortada:** quita el porcentaje elegido de casos de cada extremo, como `mean(x, trim = )` de R (puede diferir ligeramente de la de SPSS, que pondera los casos del límite).
- **Cuantiles:** por defecto, el tipo 6 de Hyndman y Fan (1996), el de SPSS; el tipo 7 es el de R, jamovi y Excel, así que con muestras pequeñas las medianas y los cuartiles pueden no coincidir con los de jamovi.
- **Asimetría y curtosis:** *G*~1~ y *G*~2~ (exceso respecto a la normal), con los errores típicos de SPSS (Joanes y Gill, 1998); los cocientes *z* son el estadístico entre su error típico.
- **Normalidad:** Shapiro-Wilk y Kolmogorov-Smirnov con la corrección de Lilliefors (paquete nortest).
- **Tablas de frecuencias:** frecuencia, porcentaje, porcentaje válido y, en las ordinales y continuas, acumulados. Las variables continuas con más de 50 valores distintos no tienen tabla (con una nota).
- **Casos extremos:** los *k* valores mayores y menores de cada variable continua, con su número de caso y, si se elige, un identificador; se marcan los atípicos según el criterio elegido.
- **Puntuaciones *z*:** se guardan como variables nuevas `z_<variable>`, calculadas con todos los casos disponibles (no por grupo).

## Opciones

<!-- comet:opciones descriptives -->

## Resultados

### Ejemplo

Ansiedad antes y después de la intervención y satisfacción, separadas por grupo, con las opciones por defecto y la asimetría y la curtosis:

<!-- comet:resultado {"analysis": "descriptives", "options": {"vars": ["ansiedad_pre", "ansiedad_post", "satisfaccion"], "split_by": ["grupo"], "skew": true, "kurt": true}} -->

La tabla tiene una columna por estadístico y una fila por variable y grupo (con *Variables en columnas*, al revés). Los estadísticos que no corresponden a un nivel de medida aparecen con una raya: `satisfaccion` es ordinal y no tiene media ni *DT*. Las variables nominales tienen además su tabla de frecuencias (las ordinales y continuas, con la opción correspondiente).

## Referencias

Hyndman, R. J. y Fan, Y. (1996). Sample quantiles in statistical packages. *The American Statistician, 50*(4), 361–365.

Joanes, D. N. y Gill, C. A. (1998). Comparing measures of sample skewness and kurtosis. *Journal of the Royal Statistical Society: Series D, 47*(1), 183–189.

Lilliefors, H. W. (1967). On the Kolmogorov-Smirnov test for normality with mean and variance unknown. *Journal of the American Statistical Association, 62*(318), 399–402.

Shapiro, S. S. y Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). *Biometrika, 52*(3–4), 591–611.
