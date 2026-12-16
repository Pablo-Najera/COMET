# Relationship

The **Relationship** menu shows how two or more quantitative variables are related. The *Titles and axes* and *Style* sections are explained in the chapter [Visualization](#cap-visualizacion).

## Scatter plot {#viz_scatter}

One point per case, with the regression line (or a smoothed curve) and, by default, Pearson's correlation in the note. With groups, one colour and one line per group.

<!-- comet:opciones viz_scatter -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_scatter", "options": {"x": "ansiedad_pre", "y": "ansiedad_post", "group": "grupo"}} -->

## Scatter plot matrix {#viz_pairs}

The scatter plots of all pairs of variables, with the distribution of each one on the diagonal and the correlations above.

<!-- comet:opciones viz_pairs -titulos-y-ejes -estilo -->

## Correlation heatmap {#viz_corrheat}

The correlation matrix as colours, with the values written in; the variables can be grouped by similarity.

<!-- comet:opciones viz_corrheat -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_corrheat", "options": {"vars": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4", "evi1", "evi2", "evi3", "evi4"], "order": "cluster"}} -->

## 2D density {#viz_density2d}

The joint density of two variables (grid of counts, filled density or contour lines); useful with many cases, when the points overlap.

<!-- comet:opciones viz_density2d -titulos-y-ejes -estilo -->
