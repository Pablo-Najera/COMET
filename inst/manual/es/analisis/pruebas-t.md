# Pruebas t

Comparan una media con un valor de referencia o dos medias entre sí. COMET tiene tres, en el menú **Pruebas t**:

| Análisis | Pregunta | Alternativas no paramétricas |
|---|---|---|
| Prueba t para una muestra | ¿La media difiere de un valor de prueba? | Wilcoxon de rangos con signo |
| Prueba t para muestras independientes | ¿Difieren las medias de dos grupos? | U de Mann-Whitney |
| Prueba t para muestras relacionadas | ¿Difieren las medias de dos medidas de los mismos casos? | Wilcoxon de rangos con signo y prueba de los signos |

En los tres se pueden analizar varias variables a la vez: cada variable (o pareja de variables) es una fila de las tablas.

## Variables

- **Una muestra:** una o varias variables dependientes continuas.
- **Muestras independientes:** una o varias variables dependientes continuas y una variable de agrupación nominal u ordinal. Si la variable de agrupación tiene más de dos categorías, en *Grupos que se comparan* se eligen las dos que se comparan; el grupo 1 es el primero en el orden de las categorías. Los casos de otros grupos o sin grupo se excluyen, con una nota.
- **Muestras relacionadas:** dos listas de variables continuas, *Primera medida* y *Segunda medida*, que se emparejan por orden: la primera de una lista con la primera de la otra, y así sucesivamente. Las dos listas deben tener el mismo número de variables.

## Cálculo

### Pruebas

- ***t* de Student:** con la varianza combinada en muestras independientes; *gl* = *n*~1~ + *n*~2~ − 2.
- ***t* de Welch** (muestras independientes): no supone varianzas iguales; los *gl* se calculan por la aproximación de Welch-Satterthwaite y no suelen ser enteros. COMET muestra Welch y Student por defecto, Welch primero, porque Welch mantiene la tasa de error tipo I cuando las varianzas y los tamaños de los grupos difieren y apenas pierde potencia cuando son iguales (Delacre, Lakens y Leys, 2017). No es recomendable elegir entre ambas según la prueba de Levene (Zimmerman, 2004).
- **Wilcoxon de rangos con signo** (una muestra y relacionadas), **U de Mann-Whitney** (independientes) y **prueba de los signos** (relacionadas). En una muestra, Wilcoxon contrasta las diferencias respecto al valor de prueba. Su *p* es **exacto** por defecto (distribución de permutación completa) o, si el cálculo exacto no es viable, de **Monte Carlo**, con su intervalo de confianza. Otros programas dan por defecto la aproximación normal; la opción *Mostrar también el p asintótico* la añade en otra columna. La prueba de los signos es una binomial exacta sobre las diferencias no nulas.

Los resultados se han validado contra `t.test()`, `wilcox.test()` y `binom.test()` de R, contra el paquete coin (*p* exactos con empates) y contra effectsize (tamaños del efecto).

### Supuestos

- **Normalidad:** prueba de Shapiro-Wilk de cada variable (una muestra), de cada variable en cada grupo (independientes) o de las diferencias (relacionadas).
- **Homogeneidad de varianzas** (independientes): prueba de Levene, centrada por defecto en la mediana (Brown y Forsythe, 1974), más robusta ante la falta de normalidad que la versión centrada en la media (Levene, 1960).

Ambas pruebas aparecen en una sola tabla. Su *p* indica si hay evidencia contra el supuesto, no si el supuesto se cumple: con muestras grandes detectan desviaciones irrelevantes y con muestras pequeñas pasan por alto desviaciones importantes. El gráfico Q-Q ayuda a valorar la forma de la distribución.

### Tamaños del efecto

- ***d* de Cohen:** diferencia de medias dividida por una desviación típica que depende del diseño:
  - Una muestra: (*M* − valor de prueba) / *DT*.
  - Independientes con *t* de Student: la *DT* combinada. Con *t* de Welch: la raíz de la media de las dos varianzas, que no supone varianzas iguales.
  - Relacionadas: la media de las dos *DT* (*d*~av~, por defecto), comparable con la *d* de un diseño entre grupos y en metaanálisis, o la *DT* de las diferencias (*d*~z~), que crece con la correlación entre las medidas (Lakens, 2013).
- ***g* de Hedges** (por defecto): *d*, que sobrestima el efecto en muestras pequeñas, con la corrección exacta del sesgo, *J*(*gl*) = Γ(*gl*/2) / (√(*gl*/2) · Γ((*gl* − 1)/2)), en lugar de la aproximación habitual.
- **Correlación biserial de rangos** (*r*~rb~), con las pruebas no paramétricas: la proporción de pares favorables menos la de desfavorables (Kerby, 2014). Las diferencias nulas se descartan, como en Wilcoxon.

Los intervalos de confianza de *d* y *g* se obtienen por la distribución *t* no centrada; el de *d*~av~, por bootstrap BCa con 5000 réplicas y semilla fija (Efron, 1987); el de *r*~rb~, por la transformación de Fisher.

### Hipótesis unilaterales

Con una hipótesis alternativa unilateral, los *p* son unilaterales y los intervalos de confianza también, de acuerdo con la hipótesis (un extremo es infinito), como en R y effectsize. Una nota lo indica bajo la tabla.

## Opciones

<!-- comet:opciones ttest_one ttest_ind ttest_paired -->

## Resultados

### Ejemplo: muestras independientes

¿Difiere la ansiedad después de la intervención entre el grupo control y el de tratamiento? Con `ansiedad_post` como variable dependiente, `grupo` como variable de agrupación y las opciones por defecto:

<!-- comet:resultado {"analysis": "ttest_ind", "options": {"vars": ["ansiedad_post"], "group": "grupo"}} -->

Cómo se leen las tablas:

1. **Descriptivos por grupo:** *n*, media, *DT*, error típico e intervalo de confianza de la media de cada grupo. Los *n* no suman 120 porque hay tres valores perdidos en `ansiedad_post`.
2. **Comprobación de supuestos:** ni Shapiro-Wilk ni Levene dan evidencia contra los supuestos, pero, como Welch no los necesita, el resultado no depende de ellos.
3. **Prueba t:** cada fila es una prueba. La *diferencia* es la media del grupo 1 menos la del grupo 2, con su error típico y su intervalo de confianza. La *g* de cada fila usa el estandarizador de su prueba (por eso pueden diferir ligeramente).

Una forma de informarlo: «La ansiedad tras la intervención fue menor en el grupo de tratamiento que en el grupo control, *t* de Welch(104.55) = 2.46, *p* = .015, *g* = 0.45, IC 95 % [0.09, 0.82]». La opción *Mostrar el informe APA* redacta un párrafo así con las referencias.

### Ejemplo: muestras relacionadas

¿Cambia la ansiedad entre antes y después de la intervención? Con `ansiedad_pre` como primera medida, `ansiedad_post` como segunda, Wilcoxon marcado y el gráfico de medias con líneas individuales:

<!-- comet:resultado {"analysis": "ttest_paired", "options": {"vars1": ["ansiedad_pre"], "vars2": ["ansiedad_post"], "wilcoxon": true, "plot_means": true, "plot_lines": true}} -->

La diferencia es primera medida menos segunda: una diferencia positiva indica que la ansiedad bajó. La *d*~z~ se refiere a la variabilidad de las diferencias, que depende de la correlación entre las medidas; para comparar con estudios de grupos independientes, conviene *d*~av~.

## Referencias

Brown, M. B. y Forsythe, A. B. (1974). Robust tests for the equality of variances. *Journal of the American Statistical Association, 69*(346), 364–367.

Delacre, M., Lakens, D. y Leys, C. (2017). Why psychologists should by default use Welch's *t*-test instead of Student's *t*-test. *International Review of Social Psychology, 30*(1), 92–101.

Efron, B. (1987). Better bootstrap confidence intervals. *Journal of the American Statistical Association, 82*(397), 171–185.

Kerby, D. S. (2014). The simple difference formula: An approach to teaching nonparametric correlation. *Comprehensive Psychology, 3*, 11.IT.3.1.

Lakens, D. (2013). Calculating and reporting effect sizes to facilitate cumulative science: A practical primer for *t*-tests and ANOVAs. *Frontiers in Psychology, 4*, 863.

Levene, H. (1960). Robust tests for equality of variances. En I. Olkin (Ed.), *Contributions to probability and statistics* (pp. 278–292). Stanford University Press.

Pratt, J. W. (1959). Remarks on zeros and ties in the Wilcoxon signed rank procedures. *Journal of the American Statistical Association, 54*(287), 655–667.

Zimmerman, D. W. (2004). A note on preliminary tests of equality of variances. *British Journal of Mathematical and Statistical Psychology, 57*(1), 173–181.
