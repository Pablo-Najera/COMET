# Regresión lineal

El análisis **Regresión lineal** (menú Regresión) ajusta un modelo de mínimos cuadrados ordinarios con predictores cuantitativos y categóricos, interacciones y bloques (regresión jerárquica), con diagnóstico de supuestos, casos influyentes y variables guardadas.

## Variables

- **Variable dependiente:** continua.
- **Predictores:** continuos, ordinales o nominales. Los categóricos entran con codificación ficticia (codificación *dummy*), frente a la categoría de referencia (la primera, por defecto).
- **Predictores añadidos en los bloques 2 y 3:** regresión jerárquica; cada bloque añade predictores al anterior y se informa del cambio en *R*².
- **Interacciones:** dobles o triples entre los predictores; cada una entra en el bloque de su último componente. Con interacciones, conviene centrar los predictores cuantitativos.

Los casos con algún valor perdido en las variables del modelo se excluyen, de modo que todos los bloques usan los mismos casos.

## Cálculo

- **Coeficientes y ajuste:** *B*, *ET*, *t*, *p*, *R*², *R*² corregido, error típico de la estimación y *F*, como `lm()` de R. El cambio en *R*² entre bloques, con la *F* de comparación de modelos, como `anova(m1, m2)`.
- **β:** *B* · *DT*(*x*) / *DT*(*y*) en cada columna del diseño, como SPSS y `parameters::standardize_parameters(method = "basic")`; en las variables ficticias (variables *dummy*; 0/1), β parcialmente tipificado, *B* / *DT*(*y*).
- **Correlaciones parcial y semiparcial:** *t* / √(*t*² + *gl*) y *t* · √((1 − *R*²)/*gl*).
- ***f*² de Cohen** de cada bloque: Δ*R*² / (1 − *R*²). El IC de *R*² se obtiene por la *F* no centrada.
- **Supuestos:** Shapiro-Wilk de los residuos; Breusch-Pagan estudentizado de Koenker; Durbin-Watson (solo tiene sentido con datos ordenados en el tiempo); tolerancia y VIF de cada columna del diseño.
- **Errores típicos robustos HC3** (MacKinnon y White, 1985): sustituyen a los clásicos en *t*, *p* e IC de los coeficientes.
- **Casos atípicos e influyentes:** los que tienen |residuo estudentizado| > 3 o distancia de Cook > 4/*n*.

Los resultados se han validado contra `lm()`, `anova()`, `AIC()`, `BIC()` y `cooks.distance()` de R y contra los paquetes parameters, performance, sandwich y lmtest.

## Opciones

<!-- comet:opciones linreg -->

## Resultados

### Ejemplo: regresión jerárquica

¿Predice el grupo la ansiedad después de la intervención, controlando la ansiedad previa? Con `ansiedad_post` como variable dependiente, `ansiedad_pre` en el bloque 1 y `grupo` en el bloque 2:

<!-- comet:resultado {"analysis": "linreg", "options": {"dv": "ansiedad_post", "block1": ["ansiedad_pre"], "block2": ["grupo"]}} -->

La tabla de ajuste da *R*² de cada bloque y su cambio; la de coeficientes, el modelo final (o todos los bloques, con la opción correspondiente). El coeficiente del grupo es la diferencia ajustada entre el grupo de tratamiento y el de referencia (control).

## Referencias

Breusch, T. S. y Pagan, A. R. (1979). A simple test for heteroscedasticity and random coefficient variation. *Econometrica, 47*(5), 1287–1294.

Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2.ª ed.). Lawrence Erlbaum.

Cook, R. D. (1977). Detection of influential observation in linear regression. *Technometrics, 19*(1), 15–18.

Koenker, R. (1981). A note on studentizing a test for heteroscedasticity. *Journal of Econometrics, 17*(1), 107–112.

MacKinnon, J. G. y White, H. (1985). Some heteroskedasticity-consistent covariance matrix estimators with improved finite sample properties. *Journal of Econometrics, 29*(3), 305–325.
