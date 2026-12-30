# ANOVA

El análisis **ANOVA** (menú ANOVA) compara medias en diseños entre-sujetos, de medidas repetidas y mixtos, con o sin covariables (ANCOVA). Un único análisis cubre todos los diseños: el tipo se deduce de las variables elegidas, y los resultados empiezan con una línea que lo describe (por ejemplo, «Diseño: ANOVA AB-CA-MR. A = grupo (2 niveles, entre-sujetos); B = tiempo (3 niveles, intra-sujetos)»).

COMET usa la notación de los diseños habitual en la docencia en español: **CA** (completamente aleatorizado: grupos independientes, factor entre-sujetos) y **MR** (medidas repetidas: factor intra-sujetos). Cada factor recibe una letra: *A-CA* es un factor entre-sujetos, *A-MR* un factor intra y *AB-CA-MR* un diseño mixto con dos factores.

## Variables

- **Variable dependiente:** una variable continua si no hay medidas repetidas. Con medidas repetidas, una variable por cada nivel del factor intra (o por cada combinación de niveles, si hay varios factores intra).
- **Factores entre-sujetos:** variables nominales u ordinales.
- **Factores intra-sujetos:** se escriben como texto, con el nombre de cada factor y sus niveles entre paréntesis: `tiempo(pre, post, seguimiento)`. Con varios factores, separados por punto y coma: `tiempo(pre, post); tarea(A, B)`. Las variables dependientes deben ir en el orden en que el último factor cambia más rápido (pre-A, pre-B, post-A, post-B). Si se deja vacío, se crea un factor *Medida* con un nivel por variable. Los resultados incluyen la tabla de correspondencia entre variables y niveles.
- **Covariables:** variables continuas (ANCOVA). Se centran en su media, como en el paquete afex.

Los casos con algún valor perdido en las variables del análisis se excluyen.

## Cálculo

- **Modelo:** modelo lineal multivariante de las medidas repetidas sobre el diseño entre-sujetos, con contrastes de suma cero. Los efectos intra se contrastan con una base ortonormal de sus contrastes, como `aov()` con `Error()` y el paquete afex.
- **Sumas de cuadrados:** tipo III por defecto, como SPSS y `car::Anova()`; tipo II o I como opción.
- **Esfericidad:** prueba de Mauchly y correcciones de Greenhouse-Geisser (por defecto) y Huynh-Feldt (con la corrección de Lecoutre, como R y car).
- **Homogeneidad de varianzas:** prueba de Levene centrada en la mediana (Brown-Forsythe) o en la media. Con covariables se calcula con los residuos del modelo, porque el supuesto se refiere a la varianza de los errores; como opción, con la variable dependiente.
- **Alternativas** (un factor entre-sujetos, sin covariables): *F* de Welch (por defecto) y de Brown-Forsythe; Kruskal-Wallis, con ε²; Friedman (un factor intra), con la *W* de Kendall. Los *p* de Kruskal-Wallis y Friedman son exactos o de Monte Carlo, como en las demás pruebas no paramétricas.
- **Tamaños del efecto:** ω²~p~ por defecto, menos sesgado que η²~p~ (Olejnik y Algina, 2003). Con factores intra-sujetos se da además, siempre, η²~G~ (generalizada; Bakeman, 2005), que es la del informe APA: ω²~p~ y η²~p~ dependen del diseño y no se comparan con las de diseños entre-sujetos. También η²~p~, ω² y η². Los intervalos de confianza se obtienen invirtiendo la *F* no centrada; los ω² negativos se truncan en 0.
- **Medias marginales estimadas:** con sus errores típicos e intervalos de confianza del modelo, como emmeans; con covariables, ajustadas a su media.
- **Comparaciones post hoc:** por factor, con Tukey (por defecto), Bonferroni, Holm, Scheffé, Benjamini-Hochberg, Benjamini-Yekutieli o sin corregir; Games-Howell y Dunn en A-CA; Durbin-Conover en A-MR. Las comparaciones no paramétricas usan *p* exactos o de Monte Carlo, con las mismas correcciones. La *d* de cada comparación es la diferencia dividida por la *DT* residual.
- **Efectos simples:** el efecto de cada factor en cada nivel del otro, en las dos direcciones (*F* conjunta y comparaciones por parejas, con Holm por defecto), y la comparación de los efectos simples entre sí (diferencias de diferencias), como `emmeans::contrast(..., interaction = )`. Con tres factores, se comparan los dos primeros en cada nivel del tercero.
- **Barras de error con factores intra:** por defecto, intra-sujetos (Cousineau, 2005; Morey, 2008), que eliminan las diferencias individuales como el propio ANOVA.

Los resultados se han validado contra `anova()`, `aov()` con `Error()`, `mauchly.test()`, `TukeyHSD()`, `oneway.test()`, `kruskal.test()` y `friedman.test()` de R y contra los paquetes car, afex, emmeans y effectsize.

## Opciones

<!-- comet:opciones anova -->

## Resultados

### Ejemplo: diseño mixto

¿Cambia la ansiedad entre antes, después y en el seguimiento, y de forma distinta en cada grupo? Con las tres medidas como variable dependiente, `tiempo(pre, post, seguimiento)` como factor intra, `grupo` como factor entre-sujetos y los efectos simples de la interacción:

<!-- comet:resultado {"analysis": "anova", "options": {"dv": ["ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"], "within": "tiempo(pre, post, seguimiento)", "between": ["grupo"], "se_factors": ["tiempo", "grupo"], "plot_means": true, "plot_x": ["tiempo"], "plot_lines": ["grupo"]}} -->

Cómo se lee:

1. **Diseño:** la línea inicial y la tabla de correspondencia confirman qué variable es cada nivel.
2. **Medias marginales estimadas:** de cada factor y de sus combinaciones.
3. **Supuestos:** con un factor intra de más de dos niveles, la prueba de Mauchly; la tabla del ANOVA da los efectos intra con la corrección de Greenhouse-Geisser.
4. **ANOVA:** una fila por efecto, con su ω²~p~ e intervalo de confianza.
5. **Efectos simples:** el efecto del tiempo en cada grupo y el del grupo en cada momento, y la comparación de los cambios entre grupos.

## Referencias

Bakeman, R. (2005). Recommended effect size statistics for repeated measures designs. *Behavior Research Methods, 37*(3), 379–384.

Brown, M. B. y Forsythe, A. B. (1974). The small sample behavior of some statistics which test the equality of several means. *Technometrics, 16*(1), 129–132.

Cousineau, D. (2005). Confidence intervals in within-subject designs: A simpler solution to Loftus and Masson's method. *Tutorials in Quantitative Methods for Psychology, 1*(1), 42–45.

Greenhouse, S. W. y Geisser, S. (1959). On methods in the analysis of profile data. *Psychometrika, 24*(2), 95–112.

Lecoutre, B. (1991). A correction for the ε̃ approximate test in repeated measures designs with two or more independent groups. *Journal of Educational Statistics, 16*(4), 371–372.

Morey, R. D. (2008). Confidence intervals from normalized data: A correction to Cousineau (2005). *Tutorials in Quantitative Methods for Psychology, 4*(2), 61–64.

Olejnik, S. y Algina, J. (2003). Generalized eta and omega squared statistics: Measures of effect size for some common research designs. *Psychological Methods, 8*(4), 434–447.

Welch, B. L. (1951). On the comparison of several mean values: An alternative approach. *Biometrika, 38*(3–4), 330–336.
