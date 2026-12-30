# Análisis de ítems y escalas

El análisis **Análisis de ítems y escalas** (menú Psicometría) reúne el análisis de los ítems y la fiabilidad de la escala: estadísticos de cada ítem, estadísticos de la escala y de cada subescala, coeficientes de fiabilidad, análisis de distractores y, en exámenes de opción múltiple, la nota corregida por azar.

## Variables y tipos de ítems

- **Ítems:** las variables de la escala.
- **Tipo de ítems:** politómicos (tipo Likert, por defecto), dicotómicos (0 = error, 1 = acierto) o de opción múltiple con **clave de respuestas** (la respuesta correcta de cada ítem, en su orden, separadas por punto y coma).
- **Subescalas:** cada una con su nombre y sus ítems. Con subescalas, lo que depende de la puntuación (ítem-resto, *D*, α y ω si se elimina) se calcula dentro de la subescala de cada ítem, y la tabla de la escala da una fila por subescala y el α estratificado del total.
- **Ítems inversos:** se invierten como mínimo + máximo − respuesta, con el mínimo y el máximo de la escala de respuesta (si se dejan en blanco, los observados en todos los ítems).

Las variables categóricas toman sus códigos numéricos o, si no los tienen, su orden (1, 2…).

## Cálculo

- **Dificultad:** proporción de aciertos (*p*), sin corregir por azar; en los politómicos, la media.
- **Ítem-resto:** correlación del ítem con la suma del resto de ítems de su (sub)escala.
- **Índice *D*** (Kelley, 1939): proporción de aciertos (o media) del 27 % de casos con puntuación más alta menos la del 27 % más baja. Los empates en el límite entran con un peso fraccional, de modo que el resultado no depende del orden de las filas. En los politómicos, se divide por la amplitud de la escala de respuesta.
- **Distractores:** proporción que elige cada opción en el total y en los grupos extremos, y correlación de elegirla con la puntuación en el resto de ítems.
- **α de Cronbach** con la matriz de covarianzas e IC de Feldt (1965), como `psych::alpha()`.
- **ω total** (McDonald, 1999) de un AFC de un factor estimado con máxima verosimilitud, con las cargas sin estandarizar, como JASP. Se refiere a la suma de los ítems tal como están, la misma puntuación que α (Flora, 2020). Como opción, con mínimos residuos y los ítems tipificados, como `psych::omega()` y jamovi; si las desviaciones típicas de los ítems son parecidas, los dos valores apenas cambian.
- **α ordinal** (Zumbo, Gadermann y Zeisser, 2007): α estandarizado con la matriz de correlaciones policóricas. Estima la fiabilidad de las variables latentes supuestas tras los ítems, no la de la puntuación observada (Chalmers, 2018).
- **KR-20**, **λ~2~** y **λ~6~** de Guttman (1945) y **dos mitades** (impares y pares), con Spearman-Brown y Guttman (Rulon).
- **α estratificado** (Cronbach, Schönemann y McKie, 1965), con subescalas sin ítems comunes.
- **Nota de examen:** aciertos − errores/(*k* − 1), con *k* opciones de respuesta; las omisiones no restan. La nota es el máximo × la puntuación corregida / número de preguntas; las notas negativas se mantienen.

## Opciones

<!-- comet:opciones items -->

## Resultados

### Ejemplo

La escala de ansiedad (`ans1`–`ans6`), con las opciones por defecto:

<!-- comet:resultado {"analysis": "items", "options": {"items": ["ans1", "ans2", "ans3", "ans4", "ans5", "ans6"]}} -->

La tabla de ítems da, para cada uno, su media, *DT*, correlación ítem-resto y α si se elimina; un ítem con una correlación ítem-resto baja, o cuyo α si se elimina supera el α de la escala, merece revisarse. La tabla de la escala da sus descriptivos y su fiabilidad.

## Referencias

Chalmers, R. P. (2018). On misconceptions and the limited usefulness of ordinal alpha. *Educational and Psychological Measurement, 78*(6), 1056–1071.

Cronbach, L. J. (1951). Coefficient alpha and the internal structure of tests. *Psychometrika, 16*(3), 297–334.

Cronbach, L. J., Schönemann, P. y McKie, D. (1965). Alpha coefficients for stratified-parallel tests. *Educational and Psychological Measurement, 25*(2), 291–312.

Feldt, L. S. (1965). The approximate sampling distribution of Kuder-Richardson reliability coefficient twenty. *Psychometrika, 30*(3), 357–370.

Flora, D. B. (2020). Your coefficient alpha is probably wrong, but which coefficient omega is right? A tutorial on using R to obtain better reliability estimates. *Advances in Methods and Practices in Psychological Science, 3*(4), 484–501.

Guttman, L. (1945). A basis for analyzing test-retest reliability. *Psychometrika, 10*(4), 255–282.

Kelley, T. L. (1939). The selection of upper and lower groups for the validation of test items. *Journal of Educational Psychology, 30*(1), 17–24.

McDonald, R. P. (1999). *Test theory: A unified treatment*. Lawrence Erlbaum.

Zumbo, B. D., Gadermann, A. M. y Zeisser, C. (2007). Ordinal versions of coefficients alpha and theta for Likert rating scales. *Journal of Modern Applied Statistical Methods, 6*(1), 21–29.
