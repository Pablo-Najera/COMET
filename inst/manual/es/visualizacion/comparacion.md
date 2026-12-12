# Comparación

El menú **Comparación** muestra diferencias de medias (u otros resúmenes) entre grupos o condiciones. Las secciones *Títulos y ejes* y *Estilo* se explican en el capítulo [Visualización](#cap-visualizacion).

## Barras de medias con IC {#viz_means}

La media de cada grupo, en barras o puntos, con barras de error (intervalo de confianza por defecto, error típico o *DT*) y, si se pide, los casos.

<!-- comet:opciones viz_means -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_means", "options": {"vars": ["ansiedad_post"], "x": "grupo", "geom": "points", "raw": true}} -->

## Gráfico de medias e interacción {#viz_interaction}

Medias de un factor en el eje horizontal, con líneas separadas para otro factor: las líneas no paralelas sugieren una interacción.

<!-- comet:opciones viz_interaction -titulos-y-ejes -estilo -->

## Piruleta {#viz_lollipop}

Un valor por categoría (la frecuencia, o la media, la mediana o la suma de una variable), con un palo y un punto; ordenada, compara muchas categorías con menos tinta que las barras.

<!-- comet:opciones viz_lollipop -titulos-y-ejes -estilo -->

## Perfiles {#viz_profile}

El perfil medio de cada grupo en varias variables, en coordenadas paralelas o en radar. Con escalas distintas, conviene usar puntuaciones *z* o POMP.

<!-- comet:opciones viz_profile -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_profile", "options": {"vars": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4"], "group": "grupo"}} -->

## Referencias

Cohen, P., Cohen, J., Aiken, L. S. y West, S. G. (1999). The problem of units and the circumstance for POMP. *Multivariate Behavioral Research, 34*(3), 315–346.
