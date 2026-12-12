# Relación

El menú **Relación** muestra cómo se relacionan dos o más variables cuantitativas. Las secciones *Títulos y ejes* y *Estilo* se explican en el capítulo [Visualización](#cap-visualizacion).

## Dispersión {#viz_scatter}

Un punto por caso, con la recta de regresión (o una curva suavizada) y, por defecto, la correlación de Pearson en la nota. Con grupos, un color y una línea por grupo.

<!-- comet:opciones viz_scatter -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_scatter", "options": {"x": "ansiedad_pre", "y": "ansiedad_post", "group": "grupo"}} -->

## Matriz de dispersión {#viz_pairs}

Los diagramas de dispersión de todas las parejas de variables, con la distribución de cada una en la diagonal y las correlaciones encima.

<!-- comet:opciones viz_pairs -titulos-y-ejes -estilo -->

## Mapa de calor de correlaciones {#viz_corrheat}

La matriz de correlaciones como colores, con los valores escritos; las variables se pueden agrupar por similitud.

<!-- comet:opciones viz_corrheat -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_corrheat", "options": {"vars": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4", "evi1", "evi2", "evi3", "evi4"], "order": "cluster"}} -->

## Densidad 2D {#viz_density2d}

La densidad conjunta de dos variables (rejilla de recuentos, densidad rellena o curvas de nivel); útil con muchos casos, cuando los puntos se solapan.

<!-- comet:opciones viz_density2d -titulos-y-ejes -estilo -->
