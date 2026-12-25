# Validación externa de COMET

Compara COMET con jamovi, JASP y SPSS con los mismos datos y las mismas opciones.
El estado de cada resultado está en `cobertura.md`.

| Archivo | Qué hace |
|---|---|
| `datos.R` | Crea `datos/validacion.csv` y `.sav` (150 casos simulados, con perdidos y empates). |
| `jamovi.R` | Ejecuta el paquete `jmv` (2.8.0) y guarda `referencias/jamovi.json`. |
| `jasp.R` | Ejecuta los módulos de JASP (0.96.0) y guarda `referencias/jasp.json`. |
| `comet.R` | Ejecuta COMET y guarda sus tablas en un JSON. |
| `spss/validacion.sps` | Sintaxis para SPSS; se ejecuta entera sobre `spss/validacion.sav`. |

Las opciones de COMET de cada caso están en `tests/testthat/validacion/casos.R`, y los
valores de jamovi y JASP que coinciden, en `tests/testthat/validacion/referencias.csv`.
`tests/testthat/test-validacion.R` comprueba que siguen coincidiendo.
Las parejas de valores se buscaron por igualdad numérica (error relativo menor que 1e-5)
dentro del mismo caso, y se revisó que cada columna fuera la del mismo estadístico.

## Repetir la comparación

1. Entorno de R 4.5 (por ejemplo, conda-forge) con `jmv`, `jsonlite` y las dependencias de JASP.
2. Clonar de `github.com/jasp-stats`, en la etiqueta v0.96.0, `jaspBase`, `jaspGraphs`, `jaspTools`,
   `jaspTTests`, `jaspAnova`, `jaspRegression`, `jaspFrequencies`, `jaspFactor`, `jaspReliability`,
   `jaspDescriptives` y sus dependencias en una misma carpeta, e instalarlos con `R CMD INSTALL`.
   Se prescindió de `multibridge` (jaspFrequencies) y de `cSEM`, `SEMsens` y `mxsem` (jaspSem), que
   estos análisis no usan. `jaspTools` necesita en su carpeta instalada `setup_complete.txt`,
   `jaspData/` y `html/jasp-html/`.
3. `Rscript dev-docs/validacion/jamovi.R salida.json`
4. `Rscript dev-docs/validacion/jasp.R salida.json carpeta_de_las_fuentes`
5. `Rscript dev-docs/validacion/comet.R salida.json`

No se han ejecutado las aplicaciones de escritorio, sino el código de R que usan por dentro.

## Otros datos (0.2.4)

La comparación se repitió con otros 12 conjuntos de datos simulados (de 60 a 1000 casos, con 0 a 2
decimales y distintos perdidos), creados con `datos.R semilla n decimales salida.csv`. Los tres guiones
leen los datos de la variable de entorno `DATOS`:

    Rscript dev-docs/validacion/datos.R 901 60 1 d1.csv
    DATOS=d1.csv Rscript dev-docs/validacion/comet.R c1.json

Diferencias que solo aparecen con algunos datos:

- **CCI(C,1) y CCI(C,k).** Si los jueces apenas difieren (*CM* de jueces menor que el de error), JASP fija en 0
  la varianza de los jueces (modelo mixto con lme4) y COMET no (ANOVA de McGraw y Wong, como `psych::ICC(lmer = FALSE)`).
- **AFE con un caso Heywood.** jamovi y JASP impiden comunalidades mayores que 1 (unicidad mínima de ,005);
  COMET muestra la solución y avisa de que es impropia.
- **Errores típicos de la logística binaria.** Difieren en la cuarta cifra: COMET los recalcula con las
  probabilidades finales; `glm`, con las de la iteración anterior.
- **Bowker.** Con pares de casillas simétricas vacías, jamovi y `mcnemar.test` no dan resultado; COMET los omite.
- **ω² negativos.** jamovi los muestra; COMET y JASP los ponen a 0.
