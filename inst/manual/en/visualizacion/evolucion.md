# Evolution

The **Evolution** menu shows change across repeated measures. The *Titles and axes* and *Style* sections are explained in the chapter [Visualization](#cap-visualizacion).

## Repeated measures line chart {#viz_lines}

The mean at each time point (and in each group), joined by lines, with error bars. By default, the bars are within-subjects (Cousineau, 2005; Morey, 2008): they remove individual differences, as repeated measures ANOVA does, and allow the time points to be compared visually.

<!-- comet:opciones viz_lines -titulos-y-ejes -estilo -->

<!-- comet:resultado {"analysis": "viz_lines", "options": {"measures": ["ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"], "group": "grupo", "labels": "Pre; Post; Follow-up"}} -->

## Individual trajectories {#viz_spaghetti}

One line per case (spaghetti plot), with the mean trajectory; it shows the variability of change that the means hide.

<!-- comet:opciones viz_spaghetti -titulos-y-ejes -estilo -->

## References

Cousineau, D. (2005). Confidence intervals in within-subject designs: A simpler solution to Loftus and Masson's method. *Tutorials in Quantitative Methods for Psychology, 1*(1), 42–45.

Morey, R. D. (2008). Confidence intervals from normalized data: A correction to Cousineau (2005). *Tutorials in Quantitative Methods for Psychology, 4*(2), 61–64.
