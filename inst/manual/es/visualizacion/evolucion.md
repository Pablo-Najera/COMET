# Evolución

El menú **Evolución** muestra el cambio a lo largo de medidas repetidas. Las secciones *Títulos y ejes* y *Estilo* se explican en el capítulo [Visualización](#cap-visualizacion).

## Líneas de medidas repetidas {#viz_lines}

La media de cada momento (y de cada grupo), unida por líneas, con barras de error. Por defecto, las barras son intra-sujetos (Cousineau, 2005; Morey, 2008): eliminan las diferencias individuales, como el ANOVA de medidas repetidas, y permiten comparar visualmente los momentos.

<!-- comet:opciones viz_lines -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_lines", "options": {"measures": ["ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"], "group": "grupo", "labels": "Pre; Post; Seguimiento"}} -->

## Trayectorias individuales {#viz_spaghetti}

Una línea por caso (gráfico de espaguetis), con la trayectoria media; muestra la variabilidad del cambio que las medias ocultan.

<!-- comet:opciones viz_spaghetti -titulos-y-ejes -estilo -->

## Referencias

Cousineau, D. (2005). Confidence intervals in within-subject designs: A simpler solution to Loftus and Masson's method. *Tutorials in Quantitative Methods for Psychology, 1*(1), 42–45.

Morey, R. D. (2008). Confidence intervals from normalized data: A correction to Cousineau (2005). *Tutorials in Quantitative Methods for Psychology, 4*(2), 61–64.
