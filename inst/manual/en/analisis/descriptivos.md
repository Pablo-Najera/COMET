# Descriptives

The **Descriptives** analysis (Descriptives menu) summarizes continuous, ordinal and nominal variables: size, central tendency, dispersion, position and shape, with frequency tables, normality tests, extreme values and plots. It can split the results by one or more grouping variables and save the standard scores.

## Variables

- **Variables:** any continuous, ordinal or nominal variable. Each measurement level gets the statistics that suit it (see *Computation*).
- **Split by:** nominal or ordinal variables. With several, their categories are crossed (for example, group × sex). The option *Add the total (not split)* also adds the row without splitting.

## Computation

- **Continuous:** all the statistics. The variance and the *SD* use *n* − 1. The coefficient of variation is *SD* / |*M*| × 100. The confidence interval of the mean is based on the *t* distribution.
- **Ordinal:** median, quartiles, percentiles, minimum, maximum and mode, computed on the order of the categories (the category at which the cumulative proportion is reached) and shown with their label.
- **Nominal:** *N*, missing and mode; they always have a frequency table.
- **Mode:** if there are several, the smallest is shown, with a note.
- **Trimmed mean:** removes the chosen percentage of cases from each end, like R's `mean(x, trim = )` (it may differ slightly from SPSS's, which weights the cases at the limit).
- **Quantiles:** by default, Hyndman and Fan's (1996) type 6, the one used by SPSS; type 7 is the one used by R, jamovi and Excel, so with small samples the medians and quartiles may differ from jamovi's.
- **Skewness and kurtosis:** *G*~1~ and *G*~2~ (excess over the normal), with SPSS's standard errors (Joanes & Gill, 1998); the *z* ratios are the statistic divided by its standard error.
- **Normality:** Shapiro-Wilk and Kolmogorov-Smirnov with Lilliefors' correction (nortest package).
- **Frequency tables:** frequency, percentage, valid percentage and, for ordinal and continuous variables, cumulative ones. Continuous variables with more than 50 distinct values have no table (with a note).
- **Extreme values:** the *k* largest and smallest values of each continuous variable, with their case number and, if chosen, an identifier; outliers are marked according to the chosen criterion.
- ***z* scores:** saved as new variables `z_<variable>`, computed with all the available cases (not by group).

## Options

<!-- comet:opciones descriptives -->

## Results

### Example

Anxiety before and after the intervention and satisfaction, split by group, with the default options plus skewness and kurtosis:

<!-- comet:resultado {"analysis": "descriptives", "options": {"vars": ["ansiedad_pre", "ansiedad_post", "satisfaccion"], "split_by": ["grupo"], "skew": true, "kurt": true}} -->

The table has one column per statistic and one row per variable and group (the other way round with *Variables in columns*). Statistics that do not apply to a measurement level appear with a dash: `satisfaccion` is ordinal and has no mean or *SD*. Nominal variables also have their frequency table (ordinal and continuous ones, with the corresponding option).

## References

Hyndman, R. J., & Fan, Y. (1996). Sample quantiles in statistical packages. *The American Statistician, 50*(4), 361–365.

Joanes, D. N., & Gill, C. A. (1998). Comparing measures of sample skewness and kurtosis. *Journal of the Royal Statistical Society: Series D, 47*(1), 183–189.

Lilliefors, H. W. (1967). On the Kolmogorov-Smirnov test for normality with mean and variance unknown. *Journal of the American Statistical Association, 62*(318), 399–402.

Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). *Biometrika, 52*(3–4), 591–611.
