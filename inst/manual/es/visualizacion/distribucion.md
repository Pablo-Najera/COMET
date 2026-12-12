# Distribución

El menú **Distribución** muestra cómo se distribuye una variable cuantitativa, en total o por grupos. Las secciones *Títulos y ejes* y *Estilo* de todos los gráficos se explican en el capítulo [Visualización](#cap-visualizacion).

## Histograma {#viz_hist}

Frecuencia (o porcentaje, o densidad) de los valores agrupados en intervalos. El número de intervalos se decide por defecto con la regla de Freedman-Diaconis, que depende de la amplitud intercuartil y es robusta ante los valores extremos.

<!-- comet:opciones viz_hist -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_hist", "options": {"vars": ["ansiedad_pre"], "curve_normal": true}} -->

## Densidad {#viz_density}

Estimación suave de la densidad (núcleo gaussiano con el ancho de banda de Silverman), útil para comparar la forma de varias distribuciones superpuestas.

<!-- comet:opciones viz_density -titulos-y-ejes -estilo -->

## Diagrama de caja {#viz_box}

Mediana, cuartiles, bigotes (hasta 1,5 veces la amplitud intercuartil) y casos atípicos de cada grupo, con la media marcada con un rombo blanco.

<!-- comet:opciones viz_box -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_box", "options": {"vars": ["ansiedad_post"], "group": "grupo"}} -->

## Violín {#viz_violin}

Densidad de cada grupo reflejada a ambos lados, con un diagrama de caja o los cuartiles en su interior.

<!-- comet:opciones viz_violin -titulos-y-ejes -estilo -->

## Puntos y nube de lluvia {#viz_dots}

Los casos individuales: dispersos, apilados o como **nube de lluvia** (*raincloud*; Allen et al., 2021), que combina la densidad, un diagrama de caja y los casos.

<!-- comet:opciones viz_dots -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_dots", "options": {"vars": ["ansiedad_post"], "group": "grupo"}} -->

## Crestas {#viz_ridge}

Una curva de densidad por grupo, escalonadas y parcialmente solapadas (*ridgeline*); útil con muchos grupos.

<!-- comet:opciones viz_ridge -titulos-y-ejes -estilo -->

## Gráfico Q-Q {#viz_qq}

Cuantiles observados frente a los de la normal: si la variable es normal, los puntos caen sobre la recta. La banda de confianza puede ser puntual o simultánea (Aldor-Noiman et al., 2013); la puntual cubre cada punto por separado, de modo que con muchos puntos es esperable que alguno quede fuera aunque los datos sean normales.

<!-- comet:opciones viz_qq -titulos-y-ejes -estilo -->

## Referencias

Aldor-Noiman, S., Brown, L. D., Buja, A., Rolke, W. y Stine, R. A. (2013). The power to see: A new graphical test of normality. *The American Statistician, 67*(4), 249–260.

Allen, M., Poggiali, D., Whitaker, K., Marshall, T. R., van Langen, J. y Kievit, R. A. (2021). Raincloud plots: A multi-platform tool for robust data visualization. *Wellcome Open Research, 4*, 63.

Freedman, D. y Diaconis, P. (1981). On the histogram as a density estimator: L₂ theory. *Zeitschrift für Wahrscheinlichkeitstheorie und verwandte Gebiete, 57*(4), 453–476.
