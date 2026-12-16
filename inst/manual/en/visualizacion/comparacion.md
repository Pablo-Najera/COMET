# Comparison

The **Comparison** menu shows differences in means (or other summaries) between groups or conditions. The *Titles and axes* and *Style* sections are explained in the chapter [Visualization](#cap-visualizacion).

## Mean bar chart with CI {#viz_means}

The mean of each group, as bars or points, with error bars (confidence interval by default, standard error or *SD*) and, if requested, the cases.

<!-- comet:opciones viz_means -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_means", "options": {"vars": ["ansiedad_post"], "x": "grupo", "geom": "points", "raw": true}} -->

## Means and interaction plot {#viz_interaction}

Means of one factor on the horizontal axis, with separate lines for another factor: non-parallel lines suggest an interaction.

<!-- comet:opciones viz_interaction -titulos-y-ejes -estilo -->

## Lollipop chart {#viz_lollipop}

One value per category (the frequency, or the mean, median or sum of a variable), with a stick and a point; sorted, it compares many categories with less ink than bars.

<!-- comet:opciones viz_lollipop -titulos-y-ejes -estilo -->

## Profiles {#viz_profile}

The mean profile of each group across several variables, in parallel coordinates or as a radar. With different scales, it is advisable to use *z* or POMP scores.

<!-- comet:opciones viz_profile -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_profile", "options": {"vars": ["apo1", "apo2", "apo3", "apo4", "pro1", "pro2", "pro3", "pro4"], "group": "grupo"}} -->

## References

Cohen, P., Cohen, J., Aiken, L. S., & West, S. G. (1999). The problem of units and the circumstance for POMP. *Multivariate Behavioral Research, 34*(3), 315–346.
