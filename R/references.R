# Referencias de los análisis ------------------------------------------------------------
#
# Con el informe APA, cada análisis muestra al final las referencias de los
# procedimientos que se han calculado y las de los paquetes de R que ha usado.
#
# - ref_db(): referencias de los procedimientos (formato APA; *cursiva*).
# - analysis_references(id, options): claves de los procedimientos y paquetes
#   de un análisis, según lo que se haya pedido.
# - package_reference(pkg): cita de un paquete (citation()), con su versión.

ref_db <- function() c(
  # Generales y descriptivos
  cohen1988 = "Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2nd ed.). Erlbaum.",
  hyndman1996 = "Hyndman, R. J., & Fan, Y. (1996). Sample quantiles in statistical packages. *The American Statistician, 50*(4), 361\u2013365.",
  joanes1998 = "Joanes, D. N., & Gill, C. A. (1998). Comparing measures of sample skewness and kurtosis. *Journal of the Royal Statistical Society: Series D, 47*(1), 183\u2013189.",
  shapiro1965 = "Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). *Biometrika, 52*(3\u20134), 591\u2013611.",
  lilliefors1967 = "Lilliefors, H. W. (1967). On the Kolmogorov-Smirnov test for normality with mean and variance unknown. *Journal of the American Statistical Association, 62*(318), 399\u2013402.",
  tukey1977 = "Tukey, J. W. (1977). *Exploratory data analysis*. Addison-Wesley.",
  steiger2004 = "Steiger, J. H. (2004). Beyond the F test: Effect size confidence intervals and tests of close fit in the analysis of variance and contrast analysis. *Psychological Methods, 9*(2), 164\u2013182.",
  # Pruebas t
  student1908 = "Student. (1908). The probable error of a mean. *Biometrika, 6*(1), 1\u201325.",
  welch1947 = "Welch, B. L. (1947). The generalization of \u2018Student\u2019s\u2019 problem when several different population variances are involved. *Biometrika, 34*(1\u20132), 28\u201335.",
  levene1960 = "Levene, H. (1960). Robust tests for equality of variances. In I. Olkin (Ed.), *Contributions to probability and statistics* (pp. 278\u2013292). Stanford University Press.",
  brown1974a = "Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. *Journal of the American Statistical Association, 69*(346), 364\u2013367.",
  mann1947 = "Mann, H. B., & Whitney, D. R. (1947). On a test of whether one of two random variables is stochastically larger than the other. *The Annals of Mathematical Statistics, 18*(1), 50\u201360.",
  wilcoxon1945 = "Wilcoxon, F. (1945). Individual comparisons by ranking methods. *Biometrics Bulletin, 1*(6), 80\u201383.",
  dixon1946 = "Dixon, W. J., & Mood, A. M. (1946). The statistical sign test. *Journal of the American Statistical Association, 41*(236), 557\u2013566.",
  hedges1981 = "Hedges, L. V. (1981). Distribution theory for Glass\u2019s estimator of effect size and related estimators. *Journal of Educational Statistics, 6*(2), 107\u2013128.",
  kerby2014 = "Kerby, D. S. (2014). The simple difference formula: An approach to teaching nonparametric correlation. *Comprehensive Psychology, 3*, Article 11.IT.3.1.",
  # ANOVA
  mauchly1940 = "Mauchly, J. W. (1940). Significance test for sphericity of a normal n-variate distribution. *The Annals of Mathematical Statistics, 11*(2), 204\u2013209.",
  greenhouse1959 = "Greenhouse, S. W., & Geisser, S. (1959). On methods in the analysis of profile data. *Psychometrika, 24*(2), 95\u2013112.",
  huynh1976 = "Huynh, H., & Feldt, L. S. (1976). Estimation of the Box correction for degrees of freedom from sample data in randomized block and split-plot designs. *Journal of Educational Statistics, 1*(1), 69\u201382.",
  lecoutre1991 = "Lecoutre, B. (1991). A correction for the \u03b5\u0303 approximate test in repeated measures designs with two or more independent groups. *Journal of Educational Statistics, 16*(4), 371\u2013372.",
  welch1951 = "Welch, B. L. (1951). On the comparison of several mean values: An alternative approach. *Biometrika, 38*(3\u20134), 330\u2013336.",
  brown1974b = "Brown, M. B., & Forsythe, A. B. (1974). The small sample behavior of some statistics which test the equality of several means. *Technometrics, 16*(1), 129\u2013132.",
  kruskal1952 = "Kruskal, W. H., & Wallis, W. A. (1952). Use of ranks in one-criterion variance analysis. *Journal of the American Statistical Association, 47*(260), 583\u2013621.",
  friedman1937 = "Friedman, M. (1937). The use of ranks to avoid the assumption of normality implicit in the analysis of variance. *Journal of the American Statistical Association, 32*(200), 675\u2013701.",
  zimmerman2004 = "Zimmerman, D. W. (2004). A note on preliminary tests of equality of variances. *British Journal of Mathematical and Statistical Psychology, 57*(1), 173\u2013181.",
  rochon2012 = "Rochon, J., Gondan, M., & Kieser, M. (2012). To test or not to test: Preliminary assessment of normality when comparing two independent samples. *BMC Medical Research Methodology, 12*, Article 81.",
  kim2005 = "Kim, S., & Olejnik, S. (2005). Bias and precision of measures of association for a fixed-effect multivariate analysis of variance model. *Multivariate Behavioral Research, 40*(4), 401\u2013421.",
  lakens2013 = "Lakens, D. (2013). Calculating and reporting effect sizes to facilitate cumulative science: A practical primer for t-tests and ANOVAs. *Frontiers in Psychology, 4*, Article 863.",
  firth1993 = "Firth, D. (1993). Bias reduction of maximum likelihood estimates. *Biometrika, 80*(1), 27\u201338.",
  heinze2002 = "Heinze, G., & Schemper, M. (2002). A solution to the problem of separation in logistic regression. *Statistics in Medicine, 21*(16), 2409\u20132419.",
  bergsma2013 = "Bergsma, W. (2013). A bias-correction for Cram\u00e9r\u2019s *V* and Tschuprow\u2019s *T*. *Journal of the Korean Statistical Society, 42*(3), 323\u2013328.",
  garrido2013 = "Garrido, L. E., Abad, F. J., & Ponsoda, V. (2013). A new look at Horn\u2019s parallel analysis with ordinal variables. *Psychological Methods, 18*(4), 454\u2013474.",
  preacher2012 = "Preacher, K. J., & Selig, J. P. (2012). Advantages of Monte Carlo confidence intervals for indirect effects. *Communication Methods and Measures, 6*(2), 77\u201398.",
  mackinnon2004 = "MacKinnon, D. P., Lockwood, C. M., & Williams, J. (2004). Confidence limits for the indirect effect: Distribution of the product and resampling methods. *Multivariate Behavioral Research, 39*(1), 99\u2013128.",
  hayduk2012 = "Hayduk, L. A., & Littvay, L. (2012). Should researchers use single indicators, best indicators, or multiple indicators in structural equation models? *BMC Medical Research Methodology, 12*, Article 159.",
  olejnik2003 = "Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared statistics: Measures of effect size for some common research designs. *Psychological Methods, 8*(4), 434\u2013447.",
  bakeman2005 = "Bakeman, R. (2005). Recommended effect size statistics for repeated measures designs. *Behavior Research Methods, 37*(3), 379\u2013384.",
  tukey1949 = "Tukey, J. W. (1949). Comparing individual means in the analysis of variance. *Biometrics, 5*(2), 99\u2013114.",
  kramer1956 = "Kramer, C. Y. (1956). Extension of multiple range tests to group means with unequal numbers of replications. *Biometrics, 12*(3), 307\u2013310.",
  holm1979 = "Holm, S. (1979). A simple sequentially rejective multiple test procedure. *Scandinavian Journal of Statistics, 6*(2), 65\u201370.",
  scheffe1953 = "Scheff\u00e9, H. (1953). A method for judging all contrasts in the analysis of variance. *Biometrika, 40*(1\u20132), 87\u2013110.",
  games1976 = "Games, P. A., & Howell, J. F. (1976). Pairwise multiple comparison procedures with unequal n\u2019s and/or variances: A Monte Carlo study. *Journal of Educational Statistics, 1*(2), 113\u2013125.",
  dunn1961 = "Dunn, O. J. (1961). Multiple comparisons among means. *Journal of the American Statistical Association, 56*(293), 52\u201364.",
  dunn1964 = "Dunn, O. J. (1964). Multiple comparisons using rank sums. *Technometrics, 6*(3), 241\u2013252.",
  conover1999 = "Conover, W. J. (1999). *Practical nonparametric statistics* (3rd ed.). Wiley.",
  # Modelos mixtos
  raudenbush2002 = "Raudenbush, S. W., & Bryk, A. S. (2002). *Hierarchical linear models: Applications and data analysis methods* (2nd ed.). Sage.",
  satterthwaite1946 = "Satterthwaite, F. E. (1946). An approximate distribution of estimates of variance components. *Biometrics Bulletin, 2*(6), 110\u2013114.",
  kenward1997 = "Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed effects from restricted maximum likelihood. *Biometrics, 53*(3), 983\u2013997.",
  nakagawa2013 = "Nakagawa, S., & Schielzeth, H. (2013). A general and simple method for obtaining *R*\u00b2 from generalized linear mixed-effects models. *Methods in Ecology and Evolution, 4*(2), 133\u2013142.",
  johnson2014 = "Johnson, P. C. D. (2014). Extension of Nakagawa & Schielzeth\u2019s *R*\u00b2~GLMM~ to random slopes models. *Methods in Ecology and Evolution, 5*(9), 944\u2013946.",
  nakagawa2017 = "Nakagawa, S., Johnson, P. C. D., & Schielzeth, H. (2017). The coefficient of determination *R*\u00b2 and intra-class correlation coefficient from generalized linear mixed-effects models revisited and expanded. *Journal of the Royal Society Interface, 14*(134), Article 20170213.",
  stram1994 = "Stram, D. O., & Lee, J. W. (1994). Variance components testing in the longitudinal mixed effects model. *Biometrics, 50*(4), 1171\u20131177.",
  westfall2014 = "Westfall, J., Kenny, D. A., & Judd, C. M. (2014). Statistical power and optimal design in experiments in which samples of participants respond to samples of stimuli. *Journal of Experimental Psychology: General, 143*(5), 2020\u20132045.",
  dunnsmyth1996 = "Dunn, P. K., & Smyth, G. K. (1996). Randomized quantile residuals. *Journal of Computational and Graphical Statistics, 5*(3), 236\u2013244.",
  ferrari2004 = "Ferrari, S., & Cribari-Neto, F. (2004). Beta regression for modelling rates and proportions. *Journal of Applied Statistics, 31*(7), 799\u2013815.",
  kubinec2023 = "Kubinec, R. (2023). Ordered beta regression: A parsimonious, well-fitting model for continuous data with lower and upper bounds. *Political Analysis, 31*(4), 519\u2013536.",
  enders2007 = "Enders, C. K., & Tofighi, D. (2007). Centering predictor variables in cross-sectional multilevel models: A new look at an old issue. *Psychological Methods, 12*(2), 121\u2013138.",
  # Correlación
  spearman1904 = "Spearman, C. (1904). The proof and measurement of association between two things. *The American Journal of Psychology, 15*(1), 72\u2013101.",
  kendall1938 = "Kendall, M. G. (1938). A new measure of rank correlation. *Biometrika, 30*(1\u20132), 81\u201393.",
  fisher1921 = "Fisher, R. A. (1921). On the \u201cprobable error\u201d of a coefficient of correlation deduced from a small sample. *Metron, 1*, 3\u201332.",
  fieller1957 = "Fieller, E. C., Hartley, H. O., & Pearson, E. S. (1957). Tests for rank correlation coefficients. I. *Biometrika, 44*(3\u20134), 470\u2013481.",
  olsson1979 = "Olsson, U. (1979). Maximum likelihood estimation of the polychoric correlation coefficient. *Psychometrika, 44*(4), 443\u2013460.",
  olsson1982 = "Olsson, U., Drasgow, F., & Dorans, N. J. (1982). The polyserial correlation coefficient. *Psychometrika, 47*(3), 337\u2013347.",
  mardia1970 = "Mardia, K. V. (1970). Measures of multivariate skewness and kurtosis with applications. *Biometrika, 57*(3), 519\u2013530.",
  steiger1980 = "Steiger, J. H. (1980). Tests for comparing elements of a correlation matrix. *Psychological Bulletin, 87*(2), 245\u2013251.",
  williams1959 = "Williams, E. J. (1959). The comparison of regression variables. *Journal of the Royal Statistical Society: Series B, 21*(2), 396\u2013399.",
  # Regresión
  breusch1979 = "Breusch, T. S., & Pagan, A. R. (1979). A simple test for heteroscedasticity and random coefficient variation. *Econometrica, 47*(5), 1287\u20131294.",
  koenker1981 = "Koenker, R. (1981). A note on studentizing a test for heteroscedasticity. *Journal of Econometrics, 17*(1), 107\u2013112.",
  durbin1950 = "Durbin, J., & Watson, G. S. (1950). Testing for serial correlation in least squares regression: I. *Biometrika, 37*(3\u20134), 409\u2013428.",
  mackinnon1985 = "MacKinnon, J. G., & White, H. (1985). Some heteroskedasticity-consistent covariance matrix estimators with improved finite sample properties. *Journal of Econometrics, 29*(3), 305\u2013325.",
  long2000 = "Long, J. S., & Ervin, L. H. (2000). Using heteroscedasticity consistent standard errors in the linear regression model. *The American Statistician, 54*(3), 217\u2013224.",
  cook1977 = "Cook, R. D. (1977). Detection of influential observation in linear regression. *Technometrics, 19*(1), 15\u201318.",
  hosmer1980 = "Hosmer, D. W., & Lemeshow, S. (1980). Goodness of fit tests for the multiple logistic regression model. *Communications in Statistics: Theory and Methods, 9*(10), 1043\u20131069.",
  brant1990 = "Brant, R. (1990). Assessing proportionality in the proportional odds model for ordinal logistic regression. *Biometrics, 46*(4), 1171\u20131178.",
  mccullagh1980 = "McCullagh, P. (1980). Regression models for ordinal data. *Journal of the Royal Statistical Society: Series B, 42*(2), 109\u2013142.",
  mcfadden1974 = "McFadden, D. (1974). Conditional logit analysis of qualitative choice behavior. In P. Zarembka (Ed.), *Frontiers in econometrics* (pp. 105\u2013142). Academic Press.",
  cox1989 = "Cox, D. R., & Snell, E. J. (1989). *Analysis of binary data* (2nd ed.). Chapman & Hall.",
  nagelkerke1991 = "Nagelkerke, N. J. D. (1991). A note on a general definition of the coefficient of determination. *Biometrika, 78*(3), 691\u2013692.",
  tjur2009 = "Tjur, T. (2009). Coefficients of determination in logistic regression models\u2014A new proposal: The coefficient of discrimination. *The American Statistician, 63*(4), 366\u2013372.",
  hanley1982 = "Hanley, J. A., & McNeil, B. J. (1982). The meaning and use of the area under a receiver operating characteristic (ROC) curve. *Radiology, 143*(1), 29\u201336.",
  agresti2013 = "Agresti, A. (2013). *Categorical data analysis* (3rd ed.). Wiley.",
  # Frecuencias
  clopper1934 = "Clopper, C. J., & Pearson, E. S. (1934). The use of confidence or fiducial limits illustrated in the case of the binomial. *Biometrika, 26*(4), 404\u2013413.",
  wilson1927 = "Wilson, E. B. (1927). Probable inference, the law of succession, and statistical inference. *Journal of the American Statistical Association, 22*(158), 209\u2013212.",
  pearson1900 = "Pearson, K. (1900). On the criterion that a given system of deviations from the probable in the case of a correlated system of variables is such that it can be reasonably supposed to have arisen from random sampling. *The London, Edinburgh, and Dublin Philosophical Magazine and Journal of Science, 50*(302), 157\u2013175.",
  yates1934 = "Yates, F. (1934). Contingency tables involving small numbers and the \u03c7\u00b2 test. *Supplement to the Journal of the Royal Statistical Society, 1*(2), 217\u2013235.",
  fisher1922 = "Fisher, R. A. (1922). On the interpretation of \u03c7\u00b2 from contingency tables, and the calculation of P. *Journal of the Royal Statistical Society, 85*(1), 87\u201394.",
  mantel1959 = "Mantel, N., & Haenszel, W. (1959). Statistical aspects of the analysis of data from retrospective studies of disease. *Journal of the National Cancer Institute, 22*(4), 719\u2013748.",
  cramer1946 = "Cram\u00e9r, H. (1946). *Mathematical methods of statistics*. Princeton University Press.",
  goodman1954 = "Goodman, L. A., & Kruskal, W. H. (1954). Measures of association for cross classifications. *Journal of the American Statistical Association, 49*(268), 732\u2013764.",
  somers1962 = "Somers, R. H. (1962). A new asymmetric measure of association for ordinal variables. *American Sociological Review, 27*(6), 799\u2013811.",
  mcnemar1947 = "McNemar, Q. (1947). Note on the sampling error of the difference between correlated proportions or percentages. *Psychometrika, 12*(2), 153\u2013157.",
  bowker1948 = "Bowker, A. H. (1948). A test for symmetry in contingency tables. *Journal of the American Statistical Association, 43*(244), 572\u2013574.",
  cochran1950 = "Cochran, W. G. (1950). The comparison of percentages in matched samples. *Biometrika, 37*(3\u20134), 256\u2013266.",
  # Psicometría
  cronbach1951 = "Cronbach, L. J. (1951). Coefficient alpha and the internal structure of tests. *Psychometrika, 16*(3), 297\u2013334.",
  feldt1965 = "Feldt, L. S. (1965). The approximate sampling distribution of Kuder-Richardson reliability coefficient twenty. *Psychometrika, 30*(3), 357\u2013370.",
  mcdonald1999 = "McDonald, R. P. (1999). *Test theory: A unified treatment*. Erlbaum.",
  zumbo2007 = "Zumbo, B. D., Gadermann, A. M., & Zeisser, C. (2007). Ordinal versions of coefficients alpha and theta for Likert rating scales. *Journal of Modern Applied Statistical Methods, 6*(1), 21\u201329.",
  kuder1937 = "Kuder, G. F., & Richardson, M. W. (1937). The theory of the estimation of test reliability. *Psychometrika, 2*(3), 151\u2013160.",
  guttman1945 = "Guttman, L. (1945). A basis for analyzing test-retest reliability. *Psychometrika, 10*(4), 255\u2013282.",
  spearman1910 = "Spearman, C. (1910). Correlation calculated from faulty data. *British Journal of Psychology, 3*(3), 271\u2013295.",
  brown1910 = "Brown, W. (1910). Some experimental results in the correlation of mental abilities. *British Journal of Psychology, 3*(3), 296\u2013322.",
  kelley1939 = "Kelley, T. L. (1939). The selection of upper and lower groups for the validation of test items. *Journal of Educational Psychology, 30*(1), 17\u201324.",
  cohen1960 = "Cohen, J. (1960). A coefficient of agreement for nominal scales. *Educational and Psychological Measurement, 20*(1), 37\u201346.",
  cohen1968 = "Cohen, J. (1968). Weighted kappa: Nominal scale agreement provision for scaled disagreement or partial credit. *Psychological Bulletin, 70*(4), 213\u2013220.",
  light1971 = "Light, R. J. (1971). Measures of response agreement for qualitative data: Some generalizations and alternatives. *Psychological Bulletin, 76*(5), 365\u2013377.",
  fleiss1971 = "Fleiss, J. L. (1971). Measuring nominal scale agreement among many raters. *Psychological Bulletin, 76*(5), 378\u2013382.",
  krippendorff2004 = "Krippendorff, K. (2004). *Content analysis: An introduction to its methodology* (2nd ed.). Sage.",
  shrout1979 = "Shrout, P. E., & Fleiss, J. L. (1979). Intraclass correlations: Uses in assessing rater reliability. *Psychological Bulletin, 86*(2), 420\u2013428.",
  mcgraw1996 = "McGraw, K. O., & Wong, S. P. (1996). Forming inferences about some intraclass correlation coefficients. *Psychological Methods, 1*(1), 30\u201346.",
  kendall1939 = "Kendall, M. G., & Babington Smith, B. (1939). The problem of m rankings. *The Annals of Mathematical Statistics, 10*(3), 275\u2013287.",
  # Dimensionalidad
  horn1965 = "Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis. *Psychometrika, 30*(2), 179\u2013185.",
  velicer1976 = "Velicer, W. F. (1976). Determining the number of components from the matrix of partial correlations. *Psychometrika, 41*(3), 321\u2013327.",
  braeken2017 = "Braeken, J., & van Assen, M. A. L. M. (2017). An empirical Kaiser criterion. *Psychological Methods, 22*(3), 450\u2013466.",
  lorenzo2011 = "Lorenzo-Seva, U., Timmerman, M. E., & Kiers, H. A. L. (2011). The Hull method for selecting the number of common factors. *Multivariate Behavioral Research, 46*(2), 340\u2013364.",
  ruscio2012 = "Ruscio, J., & Roche, B. (2012). Determining the number of factors to retain in an exploratory factor analysis using comparison data of known factorial structure. *Psychological Assessment, 24*(2), 282\u2013292.",
  achim2017 = "Achim, A. (2017). Testing the number of required dimensions in exploratory factor analysis. *The Quantitative Methods for Psychology, 13*(1), 64\u201374.",
  golino2017 = "Golino, H. F., & Epskamp, S. (2017). Exploratory graph analysis: A new approach for estimating the number of dimensions in psychological research. *PLoS ONE, 12*(6), Article e0174035.",
  golino2020 = "Golino, H., Shi, D., Christensen, A. P., Garrido, L. E., Nieto, M. D., Sadana, R., Thiyagarajan, J. A., & Martinez-Molina, A. (2020). Investigating the performance of exploratory graph analysis and traditional techniques to identify the number of latent factors: A simulation and tutorial. *Psychological Methods, 25*(3), 292\u2013320.",
  christensen2021 = "Christensen, A. P., & Golino, H. (2021). Estimating the stability of psychological dimensions via bootstrap exploratory graph analysis: A Monte Carlo simulation and tutorial. *Psych, 3*(3), 479\u2013500.",
  friedman2008 = "Friedman, J., Hastie, T., & Tibshirani, R. (2008). Sparse inverse covariance estimation with the graphical lasso. *Biostatistics, 9*(3), 432\u2013441.",
  pons2006 = "Pons, P., & Latapy, M. (2006). Computing communities in large networks using random walks. *Journal of Graph Algorithms and Applications, 10*(2), 191\u2013218.",
  blondel2008 = "Blondel, V. D., Guillaume, J.-L., Lambiotte, R., & Lefebvre, E. (2008). Fast unfolding of communities in large networks. *Journal of Statistical Mechanics: Theory and Experiment, 2008*(10), Article P10008.",
  # Análisis factorial
  kaiser1974 = "Kaiser, H. F. (1974). An index of factorial simplicity. *Psychometrika, 39*(1), 31\u201336.",
  bartlett1950 = "Bartlett, M. S. (1950). Tests of significance in factor analysis. *British Journal of Statistical Psychology, 3*(2), 77\u201385.",
  browne2001 = "Browne, M. W. (2001). An overview of analytic rotation in exploratory factor analysis. *Multivariate Behavioral Research, 36*(1), 111\u2013150.",
  carroll1953 = "Carroll, J. B. (1953). An analytical solution for approximating simple structure in factor analysis. *Psychometrika, 18*(1), 23\u201338.",
  yates1987 = "Yates, A. (1987). *Multivariate exploratory data analysis: A perspective on exploratory factor analysis*. State University of New York Press.",
  hendrickson1964 = "Hendrickson, A. E., & White, P. O. (1964). Promax: A quick method for rotation to oblique simple structure. *British Journal of Statistical Psychology, 17*(1), 65\u201370.",
  kaiser1958 = "Kaiser, H. F. (1958). The varimax criterion for analytic rotation in factor analysis. *Psychometrika, 23*(3), 187\u2013200.",
  asparouhov2009 = "Asparouhov, T., & Muth\u00e9n, B. (2009). Exploratory structural equation modeling. *Structural Equation Modeling, 16*(3), 397\u2013438.",
  kline2016 = "Kline, R. B. (2016). *Principles and practice of structural equation modeling* (4th ed.). Guilford Press.",
  maydeu2017 = "Maydeu-Olivares, A. (2017). Assessing the size of model misfit in structural equation models. *Psychometrika, 82*(3), 533\u2013558.",
  schwarz1978 = "Schwarz, G. (1978). Estimating the dimension of a model. *The Annals of Statistics, 6*(2), 461\u2013464.",
  grice2001 = "Grice, J. W. (2001). Computing and evaluating factor scores. *Psychological Methods, 6*(4), 430\u2013450.",
  beauducel2011 = "Beauducel, A. (2011). Indeterminacy of factor score estimates in slightly misspecified confirmatory factor models. *Journal of Modern Applied Statistical Methods, 10*(2), 583\u2013598.",
  ferrando2018 = "Ferrando, P. J., & Lorenzo-Seva, U. (2018). Assessing the quality and appropriateness of factor solutions and factor score estimates in exploratory item factor analysis. *Educational and Psychological Measurement, 78*(5), 762\u2013780.",
  hancock2001 = "Hancock, G. R., & Mueller, R. O. (2001). Rethinking construct reliability within latent variable systems. In R. Cudeck, S. du Toit, & D. S\u00f6rbom (Eds.), *Structural equation modeling: Present and future* (pp. 195\u2013216). Scientific Software International.",
  bentler1977 = "Bentler, P. M. (1977). Factor simplicity index and transformations. *Psychometrika, 42*(2), 277\u2013295.",
  schmid1957 = "Schmid, J., & Leiman, J. M. (1957). The development of hierarchical factor solutions. *Psychometrika, 22*(1), 53\u201361.",
  jennrich2011 = "Jennrich, R. I., & Bentler, P. M. (2011). Exploratory bi-factor analysis. *Psychometrika, 76*(4), 537\u2013549.",
  abad2017 = "Abad, F. J., Garcia-Garzon, E., Garrido, L. E., & Barrada, J. R. (2017). Iteration of partially specified target matrices: Application to the bi-factor case. *Multivariate Behavioral Research, 52*(4), 416\u2013429.",
  garciagarzon2019 = "Garcia-Garzon, E., Abad, F. J., & Garrido, L. E. (2019). Improving bi-factor exploratory modeling: Empirical target rotation based on loading differences. *Methodology, 15*(2), 45. https://doi.org/10.1027/1614-2241/a000163",
  rodriguez2016a = "Rodriguez, A., Reise, S. P., & Haviland, M. G. (2016). Evaluating bifactor models: Calculating and interpreting statistical indices. *Psychological Methods, 21*(2), 137\u2013150.",
  rodriguez2016b = "Rodriguez, A., Reise, S. P., & Haviland, M. G. (2016). Applying bifactor statistical indices in the evaluation of psychological measures. *Journal of Personality Assessment, 98*(3), 223\u2013237.",
  yung1999 = "Yung, Y.-F., Thissen, D., & McLeod, L. D. (1999). On the relationship between the higher-order factor model and the hierarchical factor model. *Psychometrika, 64*(2), 113\u2013128.",
  meredith1993 = "Meredith, W. (1993). Measurement invariance, factor analysis and factorial invariance. *Psychometrika, 58*(4), 525\u2013543.",
  chen2007 = "Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of measurement invariance. *Structural Equation Modeling, 14*(3), 464\u2013504.",
  cheung2002 = "Cheung, G. W., & Rensvold, R. B. (2002). Evaluating goodness-of-fit indexes for testing measurement invariance. *Structural Equation Modeling, 9*(2), 233\u2013255.",
  wu2016 = "Wu, H., & Estabrook, R. (2016). Identification of confirmatory factor analysis models of different levels of invariance for ordered categorical outcomes. *Psychometrika, 81*(4), 1014\u20131045.",
  satorra2001 = "Satorra, A., & Bentler, P. M. (2001). A scaled difference chi-square test statistic for moment structure analysis. *Psychometrika, 66*(4), 507\u2013514.",
  nye2011 = "Nye, C. D., & Drasgow, F. (2011). Effect size indices for analyses of measurement equivalence: Understanding the practical importance of differences between groups. *Journal of Applied Psychology, 96*(5), 966\u2013980.",
  haberman2008 = "Haberman, S. J. (2008). When can subscores have value? *Journal of Educational and Behavioral Statistics, 33*(2), 204\u2013229.",
  tibshirani1996 = "Tibshirani, R. (1996). Regression shrinkage and selection via the lasso. *Journal of the Royal Statistical Society: Series B, 58*(1), 267\u2013288.",
  zhang2010 = "Zhang, C.-H. (2010). Nearly unbiased variable selection under minimax concave penalty. *The Annals of Statistics, 38*(2), 894\u2013942.",
  jacobucci2016 = "Jacobucci, R., Grimm, K. J., & McArdle, J. J. (2016). Regularized structural equation modeling. *Structural Equation Modeling, 23*(4), 555\u2013566.",
  huang2017 = "Huang, P.-H., Chen, H., & Weng, L.-J. (2017). A penalized likelihood method for structural equation modeling. *Psychometrika, 82*(2), 329\u2013354.",
  huang2020 = "Huang, P.-H. (2020). lslx: Semi-confirmatory structural equation modeling via penalized likelihood. *Journal of Statistical Software, 93*(7), 1\u201337.",
  scharf2019 = "Scharf, F., & Nestler, S. (2019). Should regularization replace simple structure rotation in exploratory factor analysis? *Structural Equation Modeling, 26*(4), 576\u2013590.",
  tseng2009 = "Tseng, P., & Yun, S. (2009). A coordinate gradient descent method for nonsmooth separable minimization. *Mathematical Programming, 117*(1\u20132), 387\u2013423.",
  zou2005 = "Zou, H., & Hastie, T. (2005). Regularization and variable selection via the elastic net. *Journal of the Royal Statistical Society: Series B, 67*(2), 301\u2013320.",
  browne1984 = "Browne, M. W. (1984). Asymptotically distribution-free methods for the analysis of covariance structures. *British Journal of Mathematical and Statistical Psychology, 37*(1), 62\u201383.",
  satorra1994 = "Satorra, A., & Bentler, P. M. (1994). Corrections to test statistics and standard errors in covariance structure analysis. In A. von Eye & C. C. Clogg (Eds.), *Latent variables analysis: Applications for developmental research* (pp. 399\u2013419). Sage.",
  asparouhov2010 = "Asparouhov, T., & Muth\u00e9n, B. (2010). *Simple second order chi-square correction* [Technical appendix]. Muth\u00e9n & Muth\u00e9n.",
  najera2025 = "N\u00e1jera, P., Abad, F. J., & Sorrel, M. A. (2025). Is exploratory factor analysis always to be preferred? A systematic comparison of factor analytic techniques throughout the confirmatory\u2013exploratory continuum. *Psychological Methods, 30*(1), 16\u201339. https://doi.org/10.1037/met0000579",
  pillai1955 = "Pillai, K. C. S. (1955). Some new test criteria in multivariate analysis. *The Annals of Mathematical Statistics, 26*(1), 117\u2013121.",
  wilks1932 = "Wilks, S. S. (1932). Certain generalizations in the analysis of variance. *Biometrika, 24*(3/4), 471\u2013494.",
  rao1951 = "Rao, C. R. (1951). An asymptotic expansion of the distribution of Wilks' criterion. *Bulletin of the International Statistical Institute, 33*(2), 177\u2013180.",
  lawley1938 = "Lawley, D. N. (1938). A generalization of Fisher's z test. *Biometrika, 30*(1/2), 180\u2013187.",
  hotelling1951 = "Hotelling, H. (1951). A generalized T test and measure of multivariate dispersion. In J. Neyman (Ed.), *Proceedings of the Second Berkeley Symposium on Mathematical Statistics and Probability* (pp. 23\u201341). University of California Press.",
  roy1953 = "Roy, S. N. (1953). On a heuristic method of test construction and its use in multivariate analysis. *The Annals of Mathematical Statistics, 24*(2), 220\u2013238.",
  hotelling1931 = "Hotelling, H. (1931). The generalization of Student's ratio. *The Annals of Mathematical Statistics, 2*(3), 360\u2013378.",
  box1949 = "Box, G. E. P. (1949). A general distribution theory for a class of likelihood criteria. *Biometrika, 36*(3/4), 317\u2013346.",
  brosseau2014 = "Brosseau-Liard, P. E., & Savalei, V. (2014). Adjusting incremental fit indices for nonnormality. *Multivariate Behavioral Research, 49*(5), 460\u2013470.",
  savalei2021 = "Savalei, V. (2021). Improving fit indices in structural equation modeling with categorical data. *Multivariate Behavioral Research, 56*(3), 390\u2013407.",
  bartlett1951 = "Bartlett, M. S. (1951). The effect of standardization on a \u03c7\u00b2 approximation in factor analysis. *Biometrika, 38*(3\u20134), 337\u2013344.",
  foxmonette1992 = "Fox, J., & Monette, G. (1992). Generalized collinearity diagnostics. *Journal of the American Statistical Association, 87*(417), 178\u2013183.",
  flora2020 = "Flora, D. B. (2020). Your coefficient alpha is probably wrong, but which coefficient omega is right? A tutorial on using R to obtain better reliability estimates. *Advances in Methods and Practices in Psychological Science, 3*(4), 484\u2013501.",
  bartlett1954 = "Bartlett, M. S. (1954). A note on the multiplying factors for various \u03c7\u00b2 approximations. *Journal of the Royal Statistical Society: Series B, 16*(2), 296\u2013298.",
  tabachnick2019 = "Tabachnick, B. G., & Fidell, L. S. (2019). *Using multivariate statistics* (7th ed.). Pearson.",
  delatorre2016 = "de la Torre, J., & Chiu, C.-Y. (2016). A general method of empirical Q-matrix validation. *Psychometrika, 81*(2), 253\u2013273.",
  # Valores p exactos, correcciones y valores por defecto (09-12)
  hothorn2006 = "Hothorn, T., Hornik, K., van de Wiel, M. A., & Zeileis, A. (2006). A Lego system for conditional inference. *The American Statistician, 60*(3), 257\u2013263.",
  streitberg1986 = "Streitberg, B., & R\u00f6hmel, J. (1986). Exact distributions for permutation and rank tests: An introduction to some recently published algorithms. *Statistical Software Newsletter, 12*(1), 10\u201317.",
  phipson2010 = "Phipson, B., & Smyth, G. K. (2010). Permutation p-values should never be zero: Calculating exact p-values when permutations are randomly drawn. *Statistical Applications in Genetics and Molecular Biology, 9*(1), Article 39.",
  benjamini1995 = "Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery rate: A practical and powerful approach to multiple testing. *Journal of the Royal Statistical Society: Series B, 57*(1), 289\u2013300.",
  benjamini2001 = "Benjamini, Y., & Yekutieli, D. (2001). The control of the false discovery rate in multiple testing under dependency. *The Annals of Statistics, 29*(4), 1165\u20131188.",
  fagerland2013 = "Fagerland, M. W., Lydersen, S., & Laake, P. (2013). The McNemar test for binary matched-pairs data: Mid-p and asymptotic are better than exact conditional. *BMC Medical Research Methodology, 13*, Article 91.",
  lancaster1961 = "Lancaster, H. O. (1961). Significance tests in discrete distributions. *Journal of the American Statistical Association, 56*(294), 223\u2013234.",
  newcombe1998 = "Newcombe, R. G. (1998). Interval estimation for the difference between independent proportions: Comparison of eleven methods. *Statistics in Medicine, 17*(8), 873\u2013890.",
  venzon1988 = "Venzon, D. J., & Moolgavkar, S. H. (1988). A method for computing profile-likelihood-based confidence intervals. *Journal of the Royal Statistical Society: Series C, 37*(1), 87\u201394.",
  brown2001 = "Brown, L. D., Cai, T. T., & DasGupta, A. (2001). Interval estimation for a binomial proportion. *Statistical Science, 16*(2), 101\u2013133.",
  huberty1989 = "Huberty, C. J., & Morris, J. D. (1989). Multivariate analysis versus multiple univariate analyses. *Psychological Bulletin, 105*(2), 302\u2013308.",
  delacre2017 = "Delacre, M., Lakens, D., & Leys, C. (2017). Why psychologists should by default use Welch\u2019s t-test instead of Student\u2019s t-test. *International Review of Social Psychology, 30*(1), 92\u2013101.",
  # Revisión de las decisiones estadísticas (10-12)
  pratt1959 = "Pratt, J. W. (1959). Remarks on zeros and ties in the Wilcoxon signed rank procedures. *Journal of the American Statistical Association, 54*(287), 655\u2013667.",
  bonett2000 = "Bonett, D. G., & Wright, T. A. (2000). Sample size requirements for estimating Pearson, Kendall and Spearman correlations. *Psychometrika, 65*(1), 23\u201328.",
  efron1987 = "Efron, B. (1987). Better bootstrap confidence intervals. *Journal of the American Statistical Association, 82*(397), 171\u2013185.",
  cousineau2005 = "Cousineau, D. (2005). Confidence intervals in within-subject designs: A simpler solution to Loftus and Masson\u2019s method. *Tutorials in Quantitative Methods for Psychology, 1*(1), 42\u201345.",
  morey2008 = "Morey, R. D. (2008). Confidence intervals from normalized data: A correction to Cousineau (2005). *Tutorials in Quantitative Methods for Psychology, 4*(2), 61\u201364.",
  delong1988 = "DeLong, E. R., DeLong, D. M., & Clarke-Pearson, D. L. (1988). Comparing the areas under two or more correlated receiver operating characteristic curves: A nonparametric approach. *Biometrics, 44*(3), 837\u2013845.",
  lecessie1991 = "le Cessie, S., & van Houwelingen, J. C. (1991). A goodness-of-fit test for binary regression models, based on smoothing methods. *Biometrics, 47*(4), 1267\u20131282.",
  hosmer1997 = "Hosmer, D. W., Hosmer, T., le Cessie, S., & Lemeshow, S. (1997). A comparison of goodness-of-fit tests for the logistic regression model. *Statistics in Medicine, 16*(9), 965\u2013980.",
  chalmers2018 = "Chalmers, R. P. (2018). On misconceptions and the limited usefulness of ordinal alpha. *Educational and Psychological Measurement, 78*(6), 1056\u20131071.",
  lin2010 = "Lin, G.-C., Wen, Z., Marsh, H. W., & Lin, H.-S. (2010). Structural equation models of latent interactions: Clarification of orthogonalizing and double-mean-centering strategies. *Structural Equation Modeling, 17*(3), 374\u2013391. https://doi.org/10.1080/10705511.2010.488999",
  marsh2004 = "Marsh, H. W., Wen, Z., & Hau, K.-T. (2004). Structural equation models of latent interactions: Evaluation of alternative estimation strategies and indicator construction. *Psychological Methods, 9*(3), 275\u2013300. https://doi.org/10.1037/1082-989X.9.3.275",
  royston1995 = "Royston, P. (1995). Remark AS R94: A remark on algorithm AS 181: The W-test for normality. *Journal of the Royal Statistical Society. Series C (Applied Statistics), 44*(4), 547\u2013551. https://doi.org/10.2307/2986146",
  hayes2014 = "Hayes, A. F., & Preacher, K. J. (2014). Statistical mediation analysis with a multicategorical independent variable. *British Journal of Mathematical and Statistical Psychology, 67*(3), 451\u2013470. https://doi.org/10.1111/bmsp.12028",
  hayes2015 = "Hayes, A. F. (2015). An index and test of linear moderated mediation. *Multivariate Behavioral Research, 50*(1), 1\u201322. https://doi.org/10.1080/00273171.2014.962683",
  bollen1989 = "Bollen, K. A. (1989). *Structural equations with latent variables*. Wiley.",
  preacher2008 = "Preacher, K. J., & Hayes, A. F. (2008). Asymptotic and resampling strategies for assessing and comparing indirect effects in multiple mediator models. *Behavior Research Methods, 40*(3), 879\u2013891. https://doi.org/10.3758/BRM.40.3.879",
  sobel1982 = "Sobel, M. E. (1982). Asymptotic confidence intervals for indirect effects in structural equation models. *Sociological Methodology, 13*, 290\u2013312. https://doi.org/10.2307/270723",
  bekker1994 = "Bekker, P. A., Merckens, A., & Wansbeek, T. J. (1994). *Identification, equivalent models, and computer algebra*. Academic Press.",
  hayes2007 = "Hayes, A. F., & Krippendorff, K. (2007). Answering the call for a standard reliability measure for coding data. *Communication Methods and Measures, 1*(1), 77\u201389."
)

# Claves de los procedimientos y paquetes de un análisis, según sus opciones
# (ya con lo oculto en su valor por defecto). R (stats) y COMET se añaden
# siempre.
analysis_references <- function(id, o) {
  on <- function(...) any(vapply(c(...), function(x) isTRUE(o[[x]]), TRUE))
  k <- character(0); pk <- character(0)
  add <- function(cond, keys, pkgs = NULL) if (isTRUE(cond)) { k <<- c(k, keys); pk <<- c(pk, pkgs) }
  plots <- any(vapply(names(o), function(x) startsWith(x, "plot") && isTRUE(o[[x]]), TRUE))
  add(plots, NULL, c("ggplot2", if (requireNamespace("ragg", quietly = TRUE)) "ragg"))
  # Contrastes de supuestos: la nota de su tabla cita a Zimmerman y a Rochon.
  add(on("normality", "levene", "shapiro", "ranef_normality", "homoscedasticity", "sphericity", "box_m"), c("zimmerman2004", "rochon2012"))
  switch(id,
    descriptives = {
      add(on("skew", "kurt"), "joanes1998")
      add(on("median", "quartiles", "percentiles_on", "iqr"), "hyndman1996")
      add(on("shapiro"), "shapiro1965")
      add(on("lilliefors"), "lilliefors1967", "nortest")
      add(on("plot_box"), "tukey1977")
    },
    ttest_one = , ttest_ind = , ttest_paired = {
      add(on("student"), "student1908")
      add(on("welch"), "welch1947")
      add(on("shapiro"), "shapiro1965")
      add(on("levene"), if (identical(o$levene_center, "median")) c("levene1960", "brown1974a") else "levene1960")
      add(on("mann_whitney"), "mann1947")
      add(on("wilcoxon"), "wilcoxon1945")
      add(on("wilcoxon") && identical(o$zero_method, "pratt"), "pratt1959")
      add(on("mann_whitney", "wilcoxon"), c("hothorn2006", "streitberg1986"))
      add(on("welch") && on("student"), "delacre2017")
      add(on("sign"), "dixon1946")
      add(on("es_d"), "cohen1988")
      add(on("es_g"), "hedges1981")
      add(identical(o$es_standardizer, "dav") && on("es_d", "es_g"), "efron1987")
      add(id == "ttest_paired" && on("es_d", "es_g"), "lakens2013")
      add(on("es_rb") && on("mann_whitney", "wilcoxon", "sign"), "kerby2014")
      add(on("es_ci") && on("es_d", "es_g"), "steiger2004")
    },
    manova = {
      add(on("plot_means") && !identical(o$plot_ci_type, "between") && isTRUE(nzchar(o$within %||% "")), c("cousineau2005", "morey2008"))
      add(TRUE, "tabachnick2019")
      add(on("mv_pillai"), "pillai1955")
      add(on("mv_wilks"), c("wilks1932", "rao1951"))
      add(on("mv_hotelling"), c("lawley1938", "hotelling1951"))
      add(on("mv_roy"), "roy1953")
      add(on("box_m"), "box1949")
      add(on("levene"), if (identical(o$levene_center, "median")) c("levene1960", "brown1974a") else "levene1960")
      add(on("mardia"), "mardia1970")
      add(on("normality"), "shapiro1965")
      add(on("dv_corr"), "bartlett1954")
      add(on("univariate") && identical(o$univariate_sph, "gg") && nzchar(o$within %||% ""), "greenhouse1959")
      add(on("univariate") && identical(o$univariate_sph, "hf") && nzchar(o$within %||% ""), c("huynh1976", "lecoutre1991"))
      add(on("univariate") && identical(o$univariate_adjust, "holm"), "holm1979")
      add(on("univariate") && identical(o$univariate_adjust, "bh"), "benjamini1995")
      add(on("univariate") && identical(o$univariate_adjust, "by"), "benjamini2001")
      add(on("univariate") && on("discriminant"), "huberty1989")
      add(on("es_omegap"), c("olejnik2003", "kim2005"))
      add(on("es_ci"), "steiger2004")
      ph <- length(o$posthoc_terms) > 0
      add(ph && on("ph_multivariate"), "hotelling1931")
      add(ph && on("ph_tukey"), c("tukey1949", "kramer1956"))
      add(ph && (on("ph_holm") || identical(o$ph_mv_adjust, "holm")) || (length(o$se_factors) && "holm" %in% c(o$se_adjust, o$se_compare_adjust)), "holm1979")
      add(ph && (on("ph_bh") || identical(o$ph_mv_adjust, "bh")) || (length(o$se_factors) && "bh" %in% c(o$se_adjust, o$se_compare_adjust)), "benjamini1995")
      add(ph && (on("ph_by") || identical(o$ph_mv_adjust, "by")) || (length(o$se_factors) && "by" %in% c(o$se_adjust, o$se_compare_adjust)), "benjamini2001")
      add(ph && on("ph_scheffe"), "scheffe1953")
      add(ph && on("ph_games"), "games1976")
    },
    anova = {
      add(on("plot_means") && !identical(o$plot_ci_type, "between") && length(o$dv) > 1, c("cousineau2005", "morey2008"))
      add(on("normality"), "shapiro1965")
      add(on("levene"), if (identical(o$levene_center, "median")) c("levene1960", "brown1974a") else "levene1960")
      add(on("sphericity"), "mauchly1940")
      add(on("sph_gg"), "greenhouse1959")
      add(on("sph_hf"), c("huynh1976", "lecoutre1991"))
      add(on("welch"), "welch1951")
      add(on("brown_forsythe"), "brown1974b")
      add(on("kruskal"), "kruskal1952")
      add(on("friedman"), "friedman1937")
      add(on("kruskal", "friedman") || (length(o$posthoc_terms) && on("ph_dunn", "ph_conover")), "phipson2010")
      rm_design <- length(o$dv) > 1
      add(on("es_omegap", "es_omega", "es_etag") || rm_design, "olejnik2003")
      add(on("es_etag") || rm_design, "bakeman2005")
      add(on("es_ci"), "steiger2004")
      ph <- length(o$posthoc_terms) > 0
      add(ph && on("ph_tukey"), c("tukey1949", "kramer1956"))
      add(ph && on("ph_holm") || (length(o$se_factors) && "holm" %in% c(o$se_adjust, o$se_compare_adjust)) || (ph && on("ph_dunn", "ph_conover")), "holm1979")
      add(ph && on("ph_bh") || (length(o$se_factors) && "bh" %in% c(o$se_adjust, o$se_compare_adjust)), "benjamini1995")
      add(ph && on("ph_by") || (length(o$se_factors) && "by" %in% c(o$se_adjust, o$se_compare_adjust)), "benjamini2001")
      add(ph && on("ph_scheffe"), "scheffe1953")
      add(ph && on("ph_games"), "games1976")
      add(ph && on("ph_dunn"), "dunn1964")
      add(ph && on("ph_conover"), "conover1999")
      add(ph && on("ph_d"), "cohen1988")
    },
    correlation = {
      add(on("spearman", "kendall") && on("es_ci"), "bonett2000")
      add(on("normality"), "shapiro1965")
      add(on("mardia"), "mardia1970")
      add(on("pearson") && on("es_ci"), "fisher1921")
      add(on("spearman"), c("spearman1904", if (on("es_ci")) "fieller1957"))
      add(on("kendall"), c("kendall1938", if (on("es_ci")) "fieller1957"))
      add(on("polychoric"), c("olsson1979", "olsson1982"), "psych")
      add(length(o$compare_group) > 0, "fisher1921")
      add(length(o$compare_pairs) > 0, c("steiger1980", "williams1959"))
      add(identical(o$p_adjust, "bh"), "benjamini1995")
      add(identical(o$p_adjust, "by"), "benjamini2001")
      add(identical(o$p_adjust, "holm"), "holm1979")
    },
    linreg = {
      add(on("normality"), "shapiro1965")
      add(on("homosced"), c("breusch1979", "koenker1981"))
      add(on("dw"), "durbin1950")
      add(on("hc3"), c("mackinnon1985", "long2000"))
      add(on("influence", "plot_cook", "save_cook"), "cook1977")
      add(on("f2"), "cohen1988")
      add(on("es_ci"), "steiger2004")
    },
    mixed = {
      fam <- mixed_family(o)
      add(TRUE, "raudenbush2002", "lme4")
      add(fam$linear, NULL, "lmerTest")
      add(fam$engine == "glmmTMB", NULL, "glmmTMB")
      kr <- fam$linear && identical(o$ddf, "kr") && !identical(o$estimator, "ml")
      add(fam$linear && !kr, "satterthwaite1946")
      add(kr, "kenward1997", "pbkrtest")
      add(on("r2"), c("nakagawa2013", "johnson2014"))
      add(!fam$linear, "nakagawa2017")
      add(fam$dist == "beta", "ferrari2004"); add(fam$dist == "ordbeta", "kubinec2023")
      add(on("ranova", "steps"), "stram1994")
      add(any(vapply(o$design, function(r) r$k == "center" && r$v == "group", TRUE)), "enders2007")
      add(fam$linear && on("normality"), "shapiro1965")
      add(fam$linear && on("homosced"), c("koenker1981", "brown1974a"))
      add(!fam$linear && (on("dist_check") || on("plot_qq", "plot_resid", "save_resid")), "dunnsmyth1996")
      add(on("collinearity"), "foxmonette1992")
      add(on("influence"), "cook1977")
      ph <- length(o$posthoc_terms) > 0
      add(fam$type == "continuous" && ((ph && on("ph_d")) || length(o$se_factors) > 1), "westfall2014")
      add(ph && on("ph_tukey"), c("tukey1949", "kramer1956")); add(ph && on("ph_holm"), "holm1979"); add(ph && on("ph_scheffe"), "scheffe1953")
      add(ph && on("ph_bh"), "benjamini1995"); add(ph && on("ph_by"), "benjamini2001")
    },
    logreg = {
      add(TRUE, "agresti2013")
      add(!identical(o$ci_method, "wald"), "venzon1988")
      add(on("hosmer"), "hosmer1980")
      add(on("firth"), c("firth1993", "heinze2002"))
      add(on("brant"), c("brant1990", "mccullagh1980"))
      add(on("pseudo"), c("mcfadden1974", "cox1989", "nagelkerke1991", "tjur2009"))
      add(on("classification", "plot_roc"), "delong1988")
      add(on("lecessie"), c("lecessie1991", "hosmer1997"))
      add(on("collinearity") && !identical(o$vif_type, "unweighted"), "foxmonette1992")
    },
    binomial = {
      add(identical(o$ci_method, "wilson"), c("wilson1927", "brown2001"))
      add(!identical(o$ci_method, "wilson"), "clopper1934")
      add(on("h"), "cohen1988")
    },
    chisq_gof = {
      add(TRUE, "pearson1900")
      add(on("w"), c("cohen1988", if (on("es_ci")) "steiger2004"))
    },
    chisq_ind = {
      add(TRUE, "pearson1900")
      add(on("yates"), "yates1934")
      add(on("fisher"), c("fisher1922", "lancaster1961"))
      add(on("rd") && !identical(o$rd_ci, "wald"), "newcombe1998")
      add(on("v_corr"), "bergsma2013")
      add(on("mh"), "mantel1959")
      add(on("v"), "cramer1946")
      add(on("gamma", "taub", "tauc"), "goodman1954")
      add(on("taub", "tauc"), "kendall1938")
      add(on("somers"), "somers1962")
      add(on("linear", "or", "rr", "rd"), "agresti2013")
    },
    mcnemar = {
      add(TRUE, c("mcnemar1947", "bowker1948", "cochran1950"))
      add(on("midp"), "fagerland2013")
    },
    items = {
      add(on("alpha", "alpha_drop"), "cronbach1951")
      add(on("alpha_ci"), "feldt1965")
      add(on("omega", "omega_drop"), "mcdonald1999")
      add(on("omega", "omega_drop"), if (identical(o$omega_method, "minres")) character(0) else "flora2020",
          if (identical(o$omega_method, "minres")) "psych")
      add(on("alpha_ord"), c("zumbo2007", "olsson1979", "chalmers2018"), "psych")
      add(on("kr20"), "kuder1937")
      add(on("lambda2", "lambda6", "split"), "guttman1945")
      add(on("split"), c("spearman1910", "brown1910"))
      add(on("d_index", "distractors"), "kelley1939")
    },
    dimensionality = {
      add(identical(o$cor_type, "polychoric") || identical(o$cor_type, "auto"), "olsson1979", "psych")
      add(on("pa"), "horn1965")
      add(on("pa") && (identical(o$pa_crit, "mean") || (identical(o$pa_crit %||% "auto", "auto") && !identical(o$cor_type, "pearson"))), "garrido2013")
      add(on("map"), "velicer1976", "psych")
      add(on("ekc"), "braeken2017")
      add(on("hull"), "lorenzo2011", "psych")
      add(on("cd"), "ruscio2012")
      add(on("nest"), "achim2017", "psych")
      add(on("ega"), c("golino2017", "golino2020", "friedman2008",
                        if (identical(o$ega_algorithm, "louvain")) "blondel2008" else "pons2006"))
      add(on("boot_ega"), "christensen2021")
    },
    sem = {
      add(TRUE, c("bollen1989", "kline2016", "bekker1994"), c("lavaan", "ggplot2"))
      est <- o$estimator
      add(est %in% c("MLR"), "satorra1994")
      add(est %in% c("ULSMV", "WLSMV"), "asparouhov2010")
      add(on("usrmr"), "maydeu2017")
      add(on("reliability"), "mcdonald1999")
      add(on("indirect"), if (isTRUE(o$boot)) "preacher2008" else if (identical(o$indirect_ci, "delta")) "sobel1982" else c("mackinnon2004", "preacher2012"))
      add(isTRUE(!is.na(suppressWarnings(as.numeric(o$single_rel %||% NA)))), "hayduk2012")
      add(isTRUE(o$boot) && identical(o$boot_type, "bca"), "efron1987")
      if (sem_has_int(o)) add(TRUE, c("lin2010", "marsh2004", "hayes2015"), "semTools")
      if (length(o$group)) {
        add(TRUE, NULL, "semTools")
        add(isTRUE(o$invariance), if (identical(o$inv_criteria, "cheung")) "cheung2002" else "chen2007")
        add(isTRUE(o$inv_dmacs), "nye2011")
      }
    },
    factor = {
      add(TRUE, NULL, "psych")
      if (!identical(o$model, "reg")) add(TRUE, NULL, "lavaan")
      add(on("kmo", "kmo_items"), "kaiser1974")
      add(on("bartlett"), "bartlett1950")
      if (o$model %in% c("efa", "ecfa")) {
        add(TRUE, "browne2001", "GPArotation")
        add(identical(o$rotation, "oblimin"), "carroll1953")
        add(o$rotation %in% c("geomin", "geomin_orth"), "yates1987")
        add(identical(o$rotation, "promax"), "hendrickson1964")
        add(identical(o$rotation, "varimax"), "kaiser1958")
        add(o$model == "efa", "asparouhov2009")
      }
      if (identical(o$model, "reg")) {
        add(TRUE, NULL, c("MASS", if (identical(o$reg_min, "target")) "GPArotation"))
        est <- o$estimator
        add(TRUE, c("jacobucci2016", "huang2017", "huang2020", "scharf2019", "tseng2009", "schwarz1978",
                    if (identical(o$reg_penalty, "mcp")) "zhang2010" else "tibshirani1996",
                    if (isTRUE(o$reg_smooth) && identical(o$reg_penalty, "lasso")) "zou2005",
                    if (identical(o$reg_min, "target")) "browne2001",
                    if (est %in% c("ULS", "WLS", "WLSM", "ULSM", "ULSMV", "WLSMV")) "browne1984",
                    if (est %in% c("MLR", "ULSM", "WLSM")) "satorra1994",
                    if (est %in% c("ULSMV", "WLSMV")) "asparouhov2010"))
      }
      if (identical(o$model, "ecfa"))
        add(TRUE, c("najera2025", if (identical(o$ecfa_rule, "r2")) "delatorre2016",
                    if (identical(o$ecfa_rule, "bonf")) "dunn1961",
                    if (identical(o$ecfa_rule, "r2") && on("ecfa_bic")) c("schwarz1978", "huang2017")))
      add(on("usrmr"), "maydeu2017")
      add(on("residuals"), "kline2016")
      add(on("rel_alpha"), "cronbach1951")
      add(on("rel_omega"), "mcdonald1999")
      add(on("rel_h"), "hancock2001")
      add(on("rel_fdi"), c("grice2001", "beauducel2011", "ferrando2018"))
      add(on("rel_sr", "rel_eptd"), "ferrando2018")
      add(on("simplicity"), "bentler1977")
      add(on("haberman"), "haberman2008")
      add(on("save_scores"), "grice2001")
      st <- if (o$model %in% c("efa", "cfa")) o$structure %||% "corr" else "corr"
      if (st != "corr") {
        add(on("bf_indices", "bf_iecv"), "rodriguez2016a")
        add(on("bf_arpb"), "rodriguez2016b")
        add(st == "higher" || (o$model == "efa" && !identical(o$bifactor_method, "jb")), "schmid1957")
        add(st == "higher", "yung1999")
        if (o$model == "efa" && st == "bifactor") {
          add(identical(o$bifactor_method, "jb"), "jennrich2011", "GPArotation")
          add(identical(o$bifactor_method, "slid"), c("abad2017", "garciagarzon2019", "browne2001"))
        }
      }
      if (identical(o$model, "cfa") && !identical(o$inv_type %||% "none", "none")) {
        add(TRUE, c("meredith1993", if (identical(o$inv_criteria, "cheung")) "cheung2002" else "chen2007"), "semTools")
        add(o$estimator %in% c("MLR", "ULSM", "ULSMV", "WLSM", "WLSMV"), "satorra2001")
        add(o$estimator %in% c("ULS", "ULSM", "ULSMV", "WLS", "WLSM", "WLSMV"), "wu2016")
        add(on("inv_dmacs") && identical(o$inv_type, "groups"), "nye2011")
      }
    },
    agreement = {
      add(on("fleiss", "kripp"), c("hayes2007", "efron1987"))
      add(on("cohen"), c("cohen1960", if (!identical(o$weights, "none")) "cohen1968", "light1971"))
      add(on("fleiss"), "fleiss1971")
      add(on("kripp"), "krippendorff2004")
      add(on("icc"), c("shrout1979", "mcgraw1996"))
      add(on("kendall"), "kendall1939")
    },
    NULL
  )
  list(methods = unique(k), packages = unique(pk))
}

# Cita de un paquete con su versión instalada (citation(); *cursiva*).
package_reference <- function(pkg, lang = "es") {
  if (pkg == "comet") {
    if (pub_style() == "apa") return(comet_citation())
    info <- comet_info()
    year <- if (is.na(info$date)) format(Sys.Date(), "%Y") else format(info$date, "%Y")
    aut <- comet_author_pairs()
    return(if (pub_style() == "ama") paste0(ref_ama_authors(aut), ". *COMET*. Version ", info$version, ". ", year, ". ", comet_repo_url())
           else paste0(ref_chicago_authors(aut, if (lang == "es") "y" else "and"), " ", year, ". *COMET*. Version ", info$version, ". ", comet_repo_url(), "."))
  }
  if (pub_style() != "apa") return(package_reference_style(pkg, pub_style(), lang))
  cit <- tryCatch(suppressWarnings(utils::citation(pkg)), error = function(e) NULL)
  ver <- tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) NULL)
  if (is.null(cit) || !length(cit)) return(paste0(pkg, if (!is.null(ver)) paste0(" (", ver, ")"), "."))
  txt <- paste(format(cit[1], style = "text"), collapse = " ")
  txt <- gsub("\\s+", " ", txt)
  txt <- gsub("_([^_]+)_", "*\\1*", txt)
  txt <- gsub("<(https?://[^>]+)>", "\\1", txt)
  txt <- gsub("<[^>]+>", "", txt)
  if (pkg == "base") txt <- sub("Computing\\*\\.", paste0("Computing* (version ", ver, ")."), txt)
  else if (!is.null(ver) && !grepl(ver, txt, fixed = TRUE)) txt <- paste0(txt, " (", pkg, " ", ver, ")")
  trimws(txt)
}

#' Referencias de un análisis
#'
#' Procedimientos y paquetes de R de un análisis con sus opciones, como
#' elemento de resultados.
#' @param id Identificador del análisis.
#' @param options Opciones completas.
#' @param extra Claves de referencias que añade el propio resultado (las que
#'   dependen de los datos, no solo de las opciones).
#' @param lang Idioma de los resultados (para las referencias en Chicago).
#' @return Elemento de resultados de tipo "references".
#' @export
references_item <- function(id, options, extra = NULL, lang = "es") {
  r <- analysis_references(id, options)
  r$methods <- unique(c(r$methods, extra))
  db <- ref_db()
  methods <- unname(db[intersect(r$methods, names(db))])
  # En el formato elegido (APA, AMA o Chicago), por orden alfabético.
  methods <- vapply(methods, ref_format, "", style = pub_style(), lang = lang, USE.NAMES = FALSE)
  methods <- methods[order(tolower(gsub("[^A-Za-z ]", "", methods)))]
  # Los paquetes de R van en su propio recuadro (credits_item), siempre; aquí
  # solo se cita COMET.
  structure(list(type = "references", methods = methods,
                 packages = package_reference("comet", lang)),
            class = "comet_item")
}

# Qué aporta cada paquete a un análisis (recuadro de los paquetes).
package_role <- function(pkg, id, o) {
  L <- function(es, en) list(es = es, en = en)
  model <- o$model %||% ""
  switch(pkg,
    base = L("Lenguaje y entorno de c\u00e1lculo; funciones estad\u00edsticas b\u00e1sicas (stats).",
             "Language and computing environment; basic statistical functions (stats)."),
    lavaan = if (id == "sem") L("Estimaci\u00f3n del modelo de ecuaciones estructurales, ajuste e \u00edndices de modificaci\u00f3n.",
                                "Estimation of the structural equation model, fit and modification indices.")
             else L("Estimaci\u00f3n de los modelos factoriales, ajuste e \u00edndices de modificaci\u00f3n.",
                    "Estimation of the factor models, fit and modification indices."),
    psych = switch(id,
      factor = L("KMO, Bartlett, correlaciones polic\u00f3ricas y an\u00e1lisis factoriales auxiliares.",
                 "KMO, Bartlett, polychoric correlations and auxiliary factor analyses."),
      dimensionality = L("Correlaciones polic\u00f3ricas y an\u00e1lisis factoriales (MAP, Hull, NEST).",
                         "Polychoric correlations and factor analyses (MAP, Hull, NEST)."),
      correlation = L("Correlaciones polic\u00f3ricas y tetrac\u00f3ricas.", "Polychoric and tetrachoric correlations."),
      items = L("\u03c9 (an\u00e1lisis factorial de un factor) y correlaciones polic\u00f3ricas.",
                "\u03c9 (one-factor analysis) and polychoric correlations."),
      L("Funciones psicom\u00e9tricas.", "Psychometric functions.")),
    GPArotation = if (model == "reg") L("Rotaci\u00f3n target en el extremo de menor penalizaci\u00f3n.", "Target rotation at the lowest penalty.")
                  else L("Rotaciones factoriales.", "Factor rotations."),
    semTools = if (id == "sem") L("Indicadores producto de las interacciones latentes y modelos multigrupo.",
                                  "Product indicators for latent interactions and multigroup models.")
               else L("Sintaxis de los modelos de invarianza de medida.", "Syntax of the measurement invariance models."),
    MASS = if (id == "logreg") L("Regresi\u00f3n log\u00edstica ordinal (odds proporcionales).", "Ordinal logistic regression (proportional odds).")
           else L("\u00c1lgebra matricial (inversa generalizada).", "Matrix algebra (generalized inverse)."),
    lme4 = if (!is.null(o$dv_type) && mixed_family(o)$engine == "glmmTMB") L("Estructura de los efectos aleatorios.", "Random effects structure.") else L("Estimaci\u00f3n del modelo mixto.", "Estimation of the mixed model."),
    lmerTest = L("Grados de libertad y pruebas de los efectos fijos.", "Degrees of freedom and tests of the fixed effects."),
    glmmTMB = L("Estimaci\u00f3n del modelo mixto con esta distribuci\u00f3n.", "Estimation of the mixed model with this distribution."),
    pbkrtest = L("Grados de libertad de Kenward-Roger.", "Kenward-Roger degrees of freedom."),
    nortest = L("Prueba de Lilliefors.", "Lilliefors test."),
    ggplot2 = L("Gr\u00e1ficos.", "Plots."),
    ragg = L("Dibujo de los gr\u00e1ficos en imagen.", "Rendering of plots as images."),
    L("", ""))
}

#' Paquetes de R de un análisis
#'
#' Recuadro que se añade siempre al final de los resultados: R y cada paquete
#' usado, con su versión, lo que aporta y su cita.
#' @param id Identificador del análisis.
#' @param options Opciones completas.
#' @param extra Paquetes que añade el propio resultado (los que dependen de
#'   los datos).
#' @param lang Idioma de los resultados (para las citas en Chicago).
#' @return Elemento de resultados de tipo "credits".
#' @export
credits_item <- function(id, options, extra = NULL, lang = "es") {
  pk <- unique(c(analysis_references(id, options)$packages, extra))
  pk <- c("base", sort(setdiff(pk, c("comet", "base", "stats", "utils"))))
  pk <- pk[vapply(pk, function(p) p == "base" || requireNamespace(p, quietly = TRUE), TRUE)]
  info <- comet_info()
  comet <- list(name = "COMET", version = info$version,
                role = list(es = "Interfaz, procedimientos programados en COMET y presentaci\u00f3n de los resultados.",
                            en = "Interface, procedures programmed in COMET and presentation of the results."),
                citation = package_reference("comet", lang))
  entries <- lapply(pk, function(p) list(
    name = if (p == "base") "R" else p,
    version = if (p == "base") paste(R.version$major, R.version$minor, sep = ".") else as.character(utils::packageVersion(p)),
    role = package_role(p, id, options),
    citation = package_reference(p, lang)))
  structure(list(type = "credits", packages = c(list(comet), entries)), class = "comet_item")
}

render_references <- function(it, lang) {
  T <- function(es, en) if (lang == "es") es else en
  # En AMA, las referencias van numeradas.
  part <- function(title, refs) if (length(refs)) htmltools::tagList(
    htmltools::tags$h4(class = "res-refs-sub", title),
    lapply(seq_along(refs), function(i) htmltools::tags$p(class = "res-ref",
                                                          if (pub_style() == "ama") paste0(i, ". "), markup(refs[i]))))
  htmltools::tags$section(
    class = "res-refs res-copyable",
    htmltools::tags$h3(class = "res-heading", T("Referencias", "References")),
    part(T("Procedimientos", "Procedures"), it$methods))
}

render_credits <- function(it, lang) {
  T <- function(es, en) if (lang == "es") es else en
  htmltools::tags$aside(
    class = "res-credits",
    htmltools::tags$div(
      class = "res-credits-head",
      htmltools::tags$span(class = "res-credits-title", htmltools::tags$i(class = "bi bi-box-seam"),
                           T("Software utilizado", "Software used")),
      htmltools::tags$button(type = "button", class = "cm-copy cm-copy-credits",
                             `data-done` = tr("analysis.copied", lang), T("Copiar las citas", "Copy citations"))),
    htmltools::tags$p(class = "res-credits-lead",
                      T("Estos resultados se han calculado con COMET y con estos paquetes de R, todos software libre. Si los publicas, cita COMET y los paquetes.",
                        "These results were computed with COMET and these R packages, all free software. If you publish them, please cite COMET and the packages.")),
    htmltools::tags$ul(class = "res-credits-list", lapply(it$packages, function(p) htmltools::tags$li(
      htmltools::tags$div(class = "res-credit-line",
                          htmltools::tags$strong(p$name), htmltools::tags$span(class = "res-credit-ver", p$version),
                          if (nzchar(localize(p$role, lang))) htmltools::tags$span(class = "res-credit-role", localize(p$role, lang))),
      htmltools::tags$div(class = "res-credit-cite", markup(p$citation))))))
}
