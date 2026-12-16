# Distribution

The **Distribution** menu shows how a quantitative variable is distributed, overall or by groups. The *Titles and axes* and *Style* sections of all plots are explained in the chapter [Visualization](#cap-visualizacion).

## Histogram {#viz_hist}

Frequency (or percentage, or density) of the values grouped into bins. The number of bins is decided by default with the Freedman-Diaconis rule, which depends on the interquartile range and is robust to extreme values.

<!-- comet:opciones viz_hist -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_hist", "options": {"vars": ["ansiedad_pre"], "curve_normal": true}} -->

## Density {#viz_density}

Smooth estimate of the density (Gaussian kernel with Silverman's bandwidth), useful to compare the shape of several overlaid distributions.

<!-- comet:opciones viz_density -titulos-y-ejes -estilo -->

## Box plot {#viz_box}

Median, quartiles, whiskers (up to 1.5 times the interquartile range) and outliers of each group, with the mean marked with a white diamond.

<!-- comet:opciones viz_box -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_box", "options": {"vars": ["ansiedad_post"], "group": "grupo"}} -->

## Violin plot {#viz_violin}

Density of each group mirrored on both sides, with a box plot or the quartiles inside.

<!-- comet:opciones viz_violin -titulos-y-ejes -estilo -->

## Dot and raincloud plot {#viz_dots}

The individual cases: jittered, stacked or as a **raincloud** (Allen et al., 2021), which combines the density, a box plot and the cases.

<!-- comet:opciones viz_dots -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_dots", "options": {"vars": ["ansiedad_post"], "group": "grupo"}} -->

## Ridgeline {#viz_ridge}

One density curve per group, staggered and partly overlapping; useful with many groups.

<!-- comet:opciones viz_ridge -titulos-y-ejes -estilo -->

## Q-Q plot {#viz_qq}

Observed quantiles against those of the normal: if the variable is normal, the points fall on the line. The confidence band can be pointwise or simultaneous (Aldor-Noiman et al., 2013); the pointwise one covers each point separately, so with many points some are expected to fall outside even if the data are normal.

<!-- comet:opciones viz_qq -titulos-y-ejes -estilo -->

## References

Aldor-Noiman, S., Brown, L. D., Buja, A., Rolke, W., & Stine, R. A. (2013). The power to see: A new graphical test of normality. *The American Statistician, 67*(4), 249–260.

Allen, M., Poggiali, D., Whitaker, K., Marshall, T. R., van Langen, J., & Kievit, R. A. (2021). Raincloud plots: A multi-platform tool for robust data visualization. *Wellcome Open Research, 4*, 63.

Freedman, D., & Diaconis, P. (1981). On the histogram as a density estimator: L₂ theory. *Zeitschrift für Wahrscheinlichkeitstheorie und verwandte Gebiete, 57*(4), 453–476.
