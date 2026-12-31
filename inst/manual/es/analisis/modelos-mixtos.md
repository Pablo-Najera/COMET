# Modelos mixtos

El análisis **Modelos mixtos** (menú propio de la cinta) ajusta modelos multinivel: explican una variable cuando los casos están agrupados y, por tanto, no son independientes. Sirve para pacientes en centros, estudiantes en aulas y colegios, medidas repetidas de los mismos sujetos o sujetos que responden a los mismos estímulos.

Un único análisis cubre todos los casos: se elige el tipo de variable dependiente y, en una tarjeta por nivel, qué efectos lleva el modelo.

## Antes de empezar: el formato de los datos

Cada fila es una observación (formato **largo**). Si las medidas de un sujeto están en varias columnas, hay que pasarlas antes a filas con **Datos > Reestructurar** (véase el capítulo [Datos](#cap-datos)). A diferencia del ANOVA de medidas repetidas, un sujeto con alguna medida perdida conserva las demás.

## Variables

- **Variable dependiente** y su **tipo:** continua, binaria, recuentos, aciertos sobre un total, proporciones entre 0 y 1 o tiempos.
- **Variables de agrupación:** las que identifican los grupos de cada nivel. Una basta para dos niveles.
- **VI categóricas** y **VI continuas**, de cualquier nivel.

| Tipo | Distribución y enlace | Alternativas |
|---|---|---|
| Continua | Normal | |
| Binaria | Binomial, logit | Probit |
| Recuentos | Poisson, logaritmo | Binomial negativa; exceso de ceros |
| Aciertos sobre un total | Binomial, logit | Probit |
| Entre 0 y 1 | Beta, logit | Beta ordenada, si hay valores iguales a 0 y a 1 |
| Tiempos | Gamma, logaritmo | Lognormal |

El tipo «Tiempos» es para duraciones completas. Si hay casos censurados (el suceso aún no ha ocurrido), hace falta un análisis de supervivencia.

## Especificación del modelo

En esta sección hay una tarjeta por nivel, de la agrupación más amplia a la observación, y otra por cada agrupación cruzada. COMET deduce de los datos qué agrupación está dentro de cuál y de qué nivel es cada VI: una VI que no cambia dentro de un centro (p. ej., su tamaño) es del nivel de los centros. Todo se puede corregir en la propia tarjeta.

![Tarjetas de los niveles y de las agrupaciones cruzadas](img/modelos-mixtos.png)

- **Anidadas o cruzadas.** Las aulas están anidadas en los colegios si cada una es de uno solo. Son cruzadas si los grupos de una se combinan con los de otra, como sujetos y estímulos. Si el identificador se repite (el aula 1 de cada colegio), los datos no permiten distinguirlo, y la tarjeta lo pregunta. Se admiten 5 niveles, contando el de la observación, y 3 agrupaciones cruzadas.
- **Intersecciones aleatorias:** cada grupo tiene su propia media. Están marcadas por defecto.
- **Pendientes aleatorias:** el efecto de una VI cambia de un grupo a otro. Solo se ofrecen las VI que cambian dentro de los grupos.
- **Correlaciones entre ellos:** permite que las intersecciones y las pendientes estén relacionadas. Está marcada por defecto; sin ella, el resultado depende de dónde esté el 0 de la VI.
- **Explica la intersección:** el efecto de una VI de ese nivel sobre la media de los grupos.
- **Explica la pendiente de…:** interacción entre niveles. La VI del nivel superior modera el efecto de la VI del nivel inferior.
- **Centrar:** en la media general o en la media del grupo. En la media del grupo, el coeficiente recoge solo el efecto dentro de los grupos; al añadir la media como predictor, se separa del efecto entre grupos (Enders y Tofighi, 2007).

Debajo de las tarjetas, el modelo se escribe por niveles y combinado, y cambia al marcar cada casilla.

## Cálculo

- **Estimación:** REML o ML en los modelos lineales (variable continua o lognormal), con lme4 (Bates et al., 2015). En los demás, ML con la aproximación de Laplace, con lme4 o, en los modelos que este no estima, glmmTMB (Brooks et al., 2017).
- **Pruebas:** en los modelos lineales, *F* y *t* con los grados de libertad de Satterthwaite (Kuznetsova et al., 2017) o de Kenward-Roger (1997). En los demás, Wald (*z* y χ²) o razón de verosimilitudes. Las pruebas globales son de tipo III.
- **CCI:** se calcula en el modelo nulo. Es la correlación entre dos observaciones del mismo grupo; con varios niveles anidados, suma las varianzas de los niveles superiores. Con variables no continuas, está en la escala del enlace.
- ***R*² marginal y condicional:** Nakagawa et al. (2017), con la extensión de Johnson (2014) para las pendientes aleatorias. La varianza de las pendientes cuenta tanto si están correlacionadas con las intersecciones como si no.
- **Pruebas de los efectos aleatorios:** una varianza no puede ser negativa, así que el *p* habitual es demasiado alto. Se corrige con una mezcla de distribuciones χ² (Stram y Lee, 1994).
- **AIC y BIC:** con ML, para poder comparar modelos con distintas VI. Una nota da los de REML, que son los que muestran otros programas.
- **Ajuste de la distribución:** residuos de cuantiles aleatorizados (Dunn y Smyth, 1996).
- ***d*:** diferencia dividida entre la raíz de la suma de todas las varianzas, incluidas las de los efectos aleatorios (Westfall et al., 2014).

## Si hay avisos

- **El modelo no ha convergido.** COMET ya ha probado otros optimizadores. Suele ayudar centrar o cambiar de escala las VI continuas, o simplificar los efectos aleatorios.
- **Ajuste singular.** Una varianza se estima en 0 o una correlación, en ±1: los datos no dan información suficiente sobre ese efecto. El aviso dice cuál es. COMET no lo quita por su cuenta.
- **Pocos grupos.** Con menos de 5, la varianza entre grupos se estima muy mal; es preferible incluir la variable como factor. Con menos de 30, conviene Kenward-Roger.

## Opciones

<!-- comet:opciones mixed -->

## Resultados

### Ejemplo: medidas repetidas

¿Cambia la ansiedad a lo largo del tiempo de forma distinta en cada grupo? Los datos de ejemplo se han reestructurado a formato largo, con una fila por persona y momento. La agrupación es `id`, los factores son `tiempo` (nivel 1) y `grupo` (nivel de `id`), y `grupo` explica la pendiente de `tiempo`:

<!-- comet:resultado {"analysis": "mixed", "long": {"sets": {"ansiedad": ["ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"]}, "index": "tiempo(pre, post, seguimiento)", "id": "id"}, "options": {"dv": "ansiedad", "cluster": "id", "factors": ["tiempo", "grupo"], "design": [{"k": "mod", "a": "grupo", "b": "tiempo", "v": true}]}} -->

La interacción `tiempo × grupo` indica si el cambio difiere entre los grupos. El CCI indica qué parte de la varianza se debe a diferencias estables entre las personas.

## Referencias

Bates, D., Mächler, M., Bolker, B. y Walker, S. (2015). Fitting linear mixed-effects models using lme4. *Journal of Statistical Software, 67*(1), 1–48.

Brooks, M. E., Kristensen, K., van Benthem, K. J., Magnusson, A., Berg, C. W., Nielsen, A., Skaug, H. J., Mächler, M. y Bolker, B. M. (2017). glmmTMB balances speed and flexibility among packages for zero-inflated generalized linear mixed modeling. *The R Journal, 9*(2), 378–400.

Dunn, P. K. y Smyth, G. K. (1996). Randomized quantile residuals. *Journal of Computational and Graphical Statistics, 5*(3), 236–244.

Enders, C. K. y Tofighi, D. (2007). Centering predictor variables in cross-sectional multilevel models: A new look at an old issue. *Psychological Methods, 12*(2), 121–138.

Fox, J. y Monette, G. (1992). Generalized collinearity diagnostics. *Journal of the American Statistical Association, 87*(417), 178–183.

Johnson, P. C. D. (2014). Extension of Nakagawa & Schielzeth’s *R*²~GLMM~ to random slopes models. *Methods in Ecology and Evolution, 5*(9), 944–946.

Kenward, M. G. y Roger, J. H. (1997). Small sample inference for fixed effects from restricted maximum likelihood. *Biometrics, 53*(3), 983–997.

Kubinec, R. (2023). Ordered beta regression: A parsimonious, well-fitting model for continuous data with lower and upper bounds. *Political Analysis, 31*(4), 519–536.

Kuznetsova, A., Brockhoff, P. B. y Christensen, R. H. B. (2017). lmerTest package: Tests in linear mixed effects models. *Journal of Statistical Software, 82*(13), 1–26.

Nakagawa, S., Johnson, P. C. D. y Schielzeth, H. (2017). The coefficient of determination *R*² and intra-class correlation coefficient from generalized linear mixed-effects models revisited and expanded. *Journal of the Royal Society Interface, 14*(134), Article 20170213.

Raudenbush, S. W. y Bryk, A. S. (2002). *Hierarchical linear models: Applications and data analysis methods* (2.ª ed.). Sage.

Stram, D. O. y Lee, J. W. (1994). Variance components testing in the longitudinal mixed effects model. *Biometrics, 50*(4), 1171–1177.

Westfall, J., Kenny, D. A. y Judd, C. M. (2014). Statistical power and optimal design in experiments in which samples of participants respond to samples of stimuli. *Journal of Experimental Psychology: General, 143*(5), 2020–2045.
