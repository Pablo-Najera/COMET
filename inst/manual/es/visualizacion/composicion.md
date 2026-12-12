# Composición

El menú **Composición** muestra las frecuencias y proporciones de variables categóricas. Las secciones *Títulos y ejes* y *Estilo* se explican en el capítulo [Visualización](#cap-visualizacion).

## Barras de frecuencias {#viz_bars}

Frecuencia (o porcentaje) de cada categoría, con una segunda variable en barras agrupadas, apiladas o apiladas al 100 %.

<!-- comet:opciones viz_bars -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_bars", "options": {"var": "satisfaccion", "group": "grupo", "position": "fill", "labels": true}} -->

## Mosaico {#viz_mosaic}

La tabla de contingencia de dos variables como rectángulos de área proporcional a las frecuencias; coloreados por los residuos tipificados, muestran qué casillas se apartan de la independencia.

<!-- comet:opciones viz_mosaic -titulos-y-ejes -estilo -->

## Sectores {#viz_pie}

Las proporciones de una variable como sectores de un círculo o de un anillo. Las barras suelen permitir comparaciones más precisas; los sectores conviene reservarlos para pocas categorías.

<!-- comet:opciones viz_pie -titulos-y-ejes -estilo -->
