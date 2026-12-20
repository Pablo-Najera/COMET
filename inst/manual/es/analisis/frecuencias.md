# Frecuencias

El menú **Frecuencias** reúne cuatro análisis de variables categóricas: la prueba binomial, la χ² de bondad de ajuste, la χ² de independencia (tablas de contingencia) y la prueba de McNemar para variables relacionadas.

Las pruebas exactas usan el mismo criterio que el resto del programa: por defecto, *p* exacto si es viable y, si no, de Monte Carlo, con su intervalo de confianza.

## Prueba binomial {#binomial}

Contrasta, en cada variable nominal u ordinal, la proporción de **cada categoría frente al resto** con una proporción de prueba (0,5 por defecto), como Jamovi.

- ***p* exacto** de la binomial, como `binom.test()` de R; hipótesis bilateral o unilateral.
- **Intervalo de confianza:** Wilson por defecto, con una cobertura media más cercana al nivel nominal; Clopper-Pearson garantiza al menos esa cobertura, pero es más ancho (Brown, Cai y DasGupta, 2001).
- ***h* de Cohen:** 2·arcsen(√*p*) − 2·arcsen(√*p*~0~), con el IC transformado del de la proporción.

<!-- comet:opciones binomial -->

<!-- comet:resultado {"analysis": "binomial", "options": {"vars": ["sexo"], "plot": true}} -->

## Prueba χ² de bondad de ajuste {#chisq_gof}

Contrasta si las frecuencias de una variable se ajustan a unas proporciones esperadas: iguales, por defecto, o personalizadas.

- **Proporciones personalizadas:** proporciones o pesos en el orden de las categorías, separados por punto y coma; se reescalan para que sumen 1 (por ejemplo, `1; 2; 1`).
- **Prueba exacta multinomial:** suma las probabilidades de los resultados no más probables que el observado (enumeración completa o Monte Carlo si hay demasiados resultados). Conviene con frecuencias esperadas pequeñas; el programa avisa si alguna es menor que 5.
- ***w* de Cohen:** con IC por la χ² no centrada.
- **Residuos:** tipificados, (*O* − *E*)/√*E*, y tipificados corregidos, que siguen aproximadamente una normal estándar.

<!-- comet:opciones chisq_gof -->

<!-- comet:resultado {"analysis": "chisq_gof", "options": {"var": "satisfaccion", "plot": true}} -->

## Prueba χ² de independencia {#chisq_ind}

Tabla de contingencia de dos variables (filas y columnas), opcionalmente separada por una tercera (capas), con las pruebas de independencia y las medidas de asociación.

- **Pruebas:** χ² de Pearson siempre; corrección de Yates (2 × 2), razón de verosimilitudes *G*², prueba exacta de Fisher (con su *p* bilateral y el mid-*p* de Lancaster, 1961), asociación lineal por lineal (ordinales) y Mantel-Haenszel (con capas), como `chisq.test()`, `fisher.test()` y `mantelhaen.test()` de R.
- **Medidas nominales:** *V* de Cramér por defecto; φ, coeficiente de contingencia y *V* corregida por sesgo (Bergsma, 2013), que evita la sobrestimación con tablas grandes y pocos casos. IC por la χ² no centrada; su *p* es el de la χ² de Pearson.
- **Medidas ordinales:** gamma, tau-b y tau-c de Kendall y *d* de Somers (en las dos direcciones), con errores típicos asintóticos como SPSS (Agresti, 2010).
- **Riesgo (2 × 2):** razón de ventajas (IC de Woolf), riesgo relativo (IC logarítmico) y diferencia de riesgos (IC de Newcombe por defecto, o Wald). El riesgo es la proporción de la categoría de interés (columnas; por defecto, la primera) en cada fila, y el grupo que se compara (filas; por defecto, el primero) frente al otro; con casillas a cero se suma 0,5.

<!-- comet:opciones chisq_ind -->

<!-- comet:resultado {"analysis": "chisq_ind", "options": {"rows": ["grupo"], "cols": ["satisfaccion"], "c_row": true, "c_adj": true, "gamma": true}} -->

## Prueba de McNemar {#mcnemar}

Compara proporciones en variables categóricas relacionadas (por ejemplo, la misma respuesta en dos momentos). La prueba depende de las variables:

| Variables | Prueba |
|---|---|
| Dos dicotómicas | McNemar, con la OR de los pares discordantes. |
| Dos con las mismas *k* > 2 categorías | Simetría de Bowker. |
| Tres o más dicotómicas | *Q* de Cochran (con la proporción de la primera categoría de cada variable). |

En McNemar, la prueba por defecto es la **exacta mid-*p*** de la binomial de los pares discordantes, la recomendada por Fagerland, Lydersen y Laake (2013): la exacta convencional es demasiado conservadora y la χ² falla con pocos pares discordantes. La OR de los pares discordantes lleva un IC exacto.

<!-- comet:opciones mcnemar -->

## Referencias

Agresti, A. (2010). *Analysis of ordinal categorical data* (2.ª ed.). Wiley.

Bergsma, W. (2013). A bias-correction for Cramér's *V* and Tschuprow's *T*. *Journal of the Korean Statistical Society, 42*(3), 323–328.

Brown, L. D., Cai, T. T. y DasGupta, A. (2001). Interval estimation for a binomial proportion. *Statistical Science, 16*(2), 101–133.

Cochran, W. G. (1950). The comparison of percentages in matched samples. *Biometrika, 37*(3–4), 256–266.

Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2.ª ed.). Lawrence Erlbaum.

Fagerland, M. W., Lydersen, S. y Laake, P. (2013). The McNemar test for binary matched-pairs data: Mid-p and asymptotic are better than exact conditional. *BMC Medical Research Methodology, 13*, 91.

Lancaster, H. O. (1961). Significance tests in discrete distributions. *Journal of the American Statistical Association, 56*(294), 223–234.

Newcombe, R. G. (1998). Interval estimation for the difference between independent proportions: Comparison of eleven methods. *Statistics in Medicine, 17*(8), 873–890.
