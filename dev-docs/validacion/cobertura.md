# Cobertura de la validación

Versión 0.2.4 frente a jamovi (jmv 2.8.0) y JASP 0.96.0, con `datos/validacion.csv`. SPSS: «Preparado» = está en `spss/validacion.sps`, sin resultados todavía.

|Análisis|Resultado|jamovi|JASP|SPSS|R o fórmula|Nota|
|---|---|---|---|---|---|---|
|Descriptivos|Media, mediana, moda, DT, varianza, rango, ET, IC, suma|Coincide|Coincide|Preparado (PSPP coincide)|R base|La moda de JASP con decimales es una estimación de densidad.|
|Descriptivos|Asimetría y curtosis, con su ET|Coincide|Coincide|Preparado|psych||
|Descriptivos|Percentiles, cuartiles y RIC|Coincide|Coincide|Preparado|R base (tipos 6 y 7)|Por defecto, tipo 6 (SPSS). jamovi y JASP usan el tipo 7, que en COMET es una opción. En grupos solo se ha comparado el tipo 6.|
|Descriptivos|Shapiro-Wilk|Coincide|Coincide|Preparado|stats||
|Descriptivos|Kolmogorov-Smirnov con corrección de Lilliefors|No lo da|No lo da|Preparado|nortest||
|Descriptivos|Coeficiente de variación|No lo da|Coincide|No incluido|A mano|COMET lo da en %.|
|Descriptivos|Media recortada (5 %)|No lo da|No lo da|Preparado|R base|SPSS puede dar un valor algo distinto: recorta con pesos fraccionarios.|
|Descriptivos|Frecuencias y porcentajes|Coincide|Coincide|Preparado|A mano||
|Descriptivos|Casos extremos|Coincide|No lo da|No incluido|A mano||
|Prueba t para una muestra|t de Student, diferencia de medias e IC|Coincide|Coincide|Preparado|stats||
|Prueba t para una muestra|W de Wilcoxon y p asintótico|Coincide|Coincide|Preparado|stats, coin||
|Prueba t para una muestra|p exacto o de Monte Carlo|No lo da|No lo da|No incluido|coin||
|Prueba t para una muestra|d de Cohen|Coincide|Coincide|Preparado|effectsize|El IC también coincide.|
|Prueba t para una muestra|g de Hedges|No lo da|No lo da|Preparado|effectsize||
|Prueba t para una muestra|Correlación biserial por rangos|Coincide|Coincide|No incluido|effectsize|IC comparado con JASP.|
|Prueba t para muestras independientes|t de Student y de Welch, diferencia e IC|Coincide|Coincide|Preparado (PSPP coincide)|stats||
|Prueba t para muestras independientes|U de Mann-Whitney y p asintótico|Coincide|Coincide|Preparado (PSPP coincide)|stats, coin|JASP y COMET dan la U del primer grupo; jamovi y SPSS, la menor de las dos.|
|Prueba t para muestras independientes|Levene con la media|Coincide|Coincide|Preparado (PSPP coincide)|car||
|Prueba t para muestras independientes|Levene con la mediana (por defecto)|No lo da|Coincide|No incluido|car||
|Prueba t para muestras independientes|d de Cohen|Coincide|Coincide|Preparado|effectsize|El IC de d de JASP usa el ET de Welch en su fila de Welch.|
|Prueba t para muestras independientes|g de Hedges|No lo da|Coincide|Preparado|effectsize|El IC de g de JASP difiere en la tercera cifra (otra fórmula).|
|Prueba t para muestras independientes|Correlación biserial por rangos|Coincide|Coincide|No incluido|effectsize||
|Prueba t para muestras independientes|Shapiro-Wilk|Difiere (nota)|Difiere (nota)|Preparado|stats|COMET, por grupo (como SPSS). jamovi y JASP, con los residuos juntos.|
|Prueba t para muestras relacionadas|t de Student, diferencia e IC|Coincide|Coincide|Preparado|stats||
|Prueba t para muestras relacionadas|W de Wilcoxon y p asintótico|Coincide|Coincide|Preparado|stats, coin||
|Prueba t para muestras relacionadas|Prueba de signos|No lo da|No lo da|Preparado|stats||
|Prueba t para muestras relacionadas|d_z|Coincide|Coincide|Preparado|effectsize||
|Prueba t para muestras relacionadas|d_av (por defecto)|No lo da|No lo da|Preparado|boot, fórmula||
|Prueba t para muestras relacionadas|Correlación biserial por rangos|Coincide|Coincide|No incluido|effectsize||
|Prueba t para muestras relacionadas|Shapiro-Wilk de las diferencias|Coincide|Coincide|No incluido|stats||
|ANOVA y ANCOVA|SC de tipo I, II y III, F y p|Coincide|Coincide|Preparado (PSPP coincide)|car|PSPP, solo con el tipo III.|
|ANOVA y ANCOVA|η², η² parcial y ω²|Coincide|Coincide|Preparado|effectsize|Los ω² negativos se ponen a 0 en COMET. SPSS solo da η² parcial.|
|ANOVA y ANCOVA|ω² parcial y η² generalizada|Coincide|Coincide|No incluido|effectsize, afex|ω² parcial, solo con JASP.|
|ANOVA y ANCOVA|IC de los tamaños del efecto|No lo da|Difiere (nota)|No incluido|effectsize|JASP usa otro método (diferencias de ±,002).|
|ANOVA y ANCOVA|F de Welch|Coincide|Coincide|Preparado|stats||
|ANOVA y ANCOVA|F de Brown-Forsythe|No lo da|Coincide|Preparado|Fórmula||
|ANOVA y ANCOVA|Kruskal-Wallis|Coincide|Coincide|Preparado (PSPP coincide)|stats, coin|ε² coincide.|
|ANOVA y ANCOVA|Levene en el ANOVA|Coincide|Coincide|Preparado (PSPP coincide)|car||
|ANOVA y ANCOVA|Levene en el ANCOVA|Coincide|Coincide|Preparado|car|Desde la 0.2.8, con los residuos; con la VD, como opción.|
|ANOVA y ANCOVA|Shapiro-Wilk de los residuos|Coincide|No lo da|No incluido|stats|En un factor, jamovi usa residuos tipificados (cambia la quinta cifra).|
|ANOVA y ANCOVA|Homogeneidad de pendientes|No lo da|No lo da|No incluido|stats||
|ANOVA y ANCOVA|Post hoc de Tukey, Scheffé, Bonferroni y Holm|Coincide|Coincide|Preparado (PSPP coincide)|emmeans|Holm no está en SPSS ni en PSPP.|
|ANOVA y ANCOVA|IC de la diferencia (Tukey)|No lo da|Coincide|Preparado (PSPP coincide)|emmeans||
|ANOVA y ANCOVA|Games-Howell|Coincide|Coincide|Preparado (PSPP coincide)|emmeans, fórmula||
|ANOVA y ANCOVA|Dunn|Difiere (nota)|Coincide|Preparado|Fórmula|jamovi da otro z cuando hay valores perdidos (los mete en los rangos); sin perdidos coincide.|
|ANOVA y ANCOVA|Post hoc BH y BY|No lo da|No lo da|No incluido|stats::p.adjust||
|ANOVA y ANCOVA|d de los post hoc|Coincide|Coincide|No incluido|emmeans|JASP y jamovi dan además su IC; el de JASP no se ha podido casar con ninguno de COMET.|
|ANOVA y ANCOVA|Medias marginales, ET e IC|Coincide|Coincide|Preparado|emmeans||
|ANOVA y ANCOVA|Efectos simples (omnibus y por parejas)|Coincide|Coincide|Preparado|emmeans|Por parejas, solo con jamovi.|
|ANOVA y ANCOVA|Contrastes simple, repetido, Helmert, diferencia y polinómico|Coincide|Coincide|Preparado|emmeans||
|ANOVA y ANCOVA|Contraste de desviación|Coincide|Coincide|Preparado|emmeans|COMET y JASP o jamovi eligen distinto nivel omitido; los comunes coinciden.|
|ANOVA y ANCOVA|p exacto o de Monte Carlo (Kruskal, Friedman, Dunn, Conover)|No lo da|No lo da|No incluido|coin, enumeración||
|ANOVA de medidas repetidas y mixto|SC, F, p y tamaños del efecto|Coincide|Coincide|Preparado|afex||
|ANOVA de medidas repetidas y mixto|W de Mauchly|Coincide|Coincide|Preparado|car||
|ANOVA de medidas repetidas y mixto|Greenhouse-Geisser y Huynh-Feldt|Coincide|Coincide|Preparado|afex||
|ANOVA de medidas repetidas y mixto|Efectos entre-sujetos|Coincide|Coincide|Preparado|afex||
|ANOVA de medidas repetidas y mixto|Post hoc intra|Coincide|Coincide|Preparado|emmeans|JASP da Tukey y Scheffé solo entre-sujetos.|
|ANOVA de medidas repetidas y mixto|Friedman|Coincide|Coincide|Preparado (PSPP coincide)|stats||
|ANOVA de medidas repetidas y mixto|W de Kendall (tamaño del efecto)|No lo da|Coincide|Preparado (PSPP coincide)|effectsize||
|ANOVA de medidas repetidas y mixto|Durbin-Conover|Coincide|Coincide|No incluido|Fórmula||
|MANOVA y MANCOVA|Pillai, Wilks, Hotelling y Roy|Coincide|Coincide|Preparado|stats, car|MANCOVA, solo con jamovi.|
|MANOVA y MANCOVA|ANOVA de seguimiento|Coincide|Coincide|Preparado|stats||
|MANOVA y MANCOVA|M de Box|Difiere (nota)|Difiere (nota)|Preparado|heplots|Mismo M, distinta aproximación: COMET da la F (como SPSS); jamovi y JASP, χ². Los p se parecen (,1028 y ,1027).|
|MANOVA y MANCOVA|Normalidad multivariante|Difiere (nota)|Difiere (nota)|No incluido|psych (Mardia)|COMET usa Mardia; jamovi y JASP, Shapiro-Wilk multivariante.|
|MANOVA y MANCOVA|Esfericidad de Bartlett de las VD|No lo da|No lo da|No incluido|Fórmula||
|MANOVA y MANCOVA|Función discriminante|No lo da|No lo da|No incluido|Fórmula||
|MANOVA y MANCOVA|Post hoc multivariado|No lo da|No lo da|No incluido|stats||
|Correlaciones|Pearson, Spearman y Kendall con su p|Coincide|Coincide|Preparado (PSPP coincide)|stats, coin|PSPP, solo Pearson.|
|Correlaciones|IC de Pearson|Coincide|Coincide|Preparado|stats||
|Correlaciones|IC de Spearman y Kendall|No lo da|Difiere (nota)|Preparado|Fórmula (Bonett y Wright)|JASP usa otro ET.|
|Correlaciones|Covarianzas|No lo da|Coincide|Preparado|stats||
|Correlaciones|Parciales de Pearson y Spearman|Coincide|Coincide|Preparado|Fórmula|SPSS, solo la de Pearson.|
|Correlaciones|Parcial de Kendall|Difiere (nota)|Difiere (nota)|No incluido|No se ofrece|La dan jamovi y JASP; COMET no.|
|Correlaciones|Policóricas, poliseriales y biserial|No lo da|No lo da|No incluido|psych, polycor||
|Correlaciones|Comparación de correlaciones|No lo da|No lo da|No incluido|psych||
|Regresión lineal|B, ET, t, p, IC y β|Coincide|Coincide|Preparado (PSPP coincide)|stats, parameters||
|Regresión lineal|IC de β|Coincide|No lo da|No incluido|parameters||
|Regresión lineal|R², R² ajustada, F y cambio en R²|Coincide|Coincide|Preparado (PSPP coincide)|stats||
|Regresión lineal|AIC y BIC|Coincide|Coincide|Preparado|stats||
|Regresión lineal|Correlación parcial y semiparcial|No lo da|Coincide|Preparado|Fórmula||
|Regresión lineal|Tolerancia y VIF|Coincide|Coincide|Preparado (PSPP coincide)|performance|En modelos de varios bloques, el VIF es el del modelo final.|
|Regresión lineal|Durbin-Watson|Coincide|Coincide|Preparado|lmtest|El p de jamovi y JASP es bootstrap y cambia cada vez.|
|Regresión lineal|Shapiro-Wilk de los residuos|Coincide|No lo da|No incluido|stats||
|Regresión lineal|Breusch-Pagan|No lo da|No lo da|No incluido|lmtest||
|Regresión lineal|Errores típicos HC3|No lo da|No lo da|No incluido|sandwich||
|Regresión lineal|Distancia de Cook|Coincide|Coincide|No incluido|stats|jamovi solo da el resumen; con JASP, caso a caso.|
|Regresión logística|Binaria: B, ET, z, p, IC y OR|Coincide|Coincide|Preparado (PSPP coincide)|stats||
|Regresión logística|Binaria: −2LL, χ², AIC y BIC|Coincide|Coincide|Preparado (PSPP coincide)|stats||
|Regresión logística|Binaria: pseudo-R²|Coincide|Coincide|Preparado (PSPP coincide)|performance|JASP da los de Nagelkerke y Cox-Snell del segundo bloque respecto al primero.|
|Regresión logística|Tabla de clasificación|Coincide|Coincide|Preparado (PSPP coincide)|A mano||
|Regresión logística|Hosmer-Lemeshow|No lo da|No lo da|Preparado|performance||
|Regresión logística|le Cessie-van Houwelingen|No lo da|No lo da|No incluido|rms||
|Regresión logística|Área bajo la curva (DeLong)|Coincide|Coincide|No incluido|Fórmula|COMET la da con tres decimales.|
|Regresión logística|Tolerancia y VIF|Coincide|Coincide|No incluido|car|Desde la 0.2.8, ponderado por el modelo; sin ponderar, como opción (siempre en la multinomial).|
|Regresión logística|IC por verosimilitud perfilada|No lo da|Coincide|Preparado|stats, MASS|JASP, en la binaria: cambia la quinta o sexta cifra.|
|Regresión logística|Probit (solo en la ordinal)|No lo da|No lo da|Preparado|MASS|JASP solo ofrece el probit en la regresión binaria.|
|Regresión logística|Firth|No lo da|Coincide|No incluido|brglm2|B, IC y χ² coinciden. El ET y el p de JASP son otros (varianza y χ² penalizadas de logistf).|
|Regresión logística|Ordinal: B, ET, p e IC|Coincide|Coincide|Preparado|MASS|ERROR ENCONTRADO: el ET y el p de los umbrales, desde el segundo, estaban mal. Corregido en la rama validacion. JASP ajusta con otro programa (VGAM): B coincide y el ET cambia un 1 %.|
|Regresión logística|Ordinal: ajuste|Coincide|Coincide|Preparado|MASS, performance|El Cox-Snell y el Nagelkerke de jamovi están mal: dividen por n × categorías.|
|Regresión logística|Prueba de Brant|No lo da|No lo da|No incluido|Simulación|SPSS da otra prueba de líneas paralelas.|
|Regresión logística|Multinomial: B, ET, p e IC|Coincide|Coincide|Preparado|nnet||
|Regresión logística|Multinomial: ajuste|Coincide|Coincide|Preparado|nnet, performance|Mismo problema de jamovi con Cox-Snell y Nagelkerke.|
|Regresión logística|Prueba de razón de verosimilitudes de cada predictor|Coincide|No lo da|Preparado|stats||
|Una proporción|Binomial exacta|Coincide|Coincide|Preparado (PSPP coincide)|stats|SPSS y PSPP dan el p unilateral.|
|Una proporción|IC de Clopper-Pearson|Coincide|Coincide|No incluido|stats||
|Una proporción|IC de Wilson|No lo da|No lo da|No incluido|stats||
|Una proporción|h de Cohen|No lo da|No lo da|No incluido|Fórmula||
|χ² de bondad de ajuste|χ² con proporciones iguales o distintas|Coincide|Coincide|Preparado|stats|JASP, solo con iguales; jamovi, solo con distintas.|
|χ² de bondad de ajuste|Multinomial exacta|No lo da|No lo da|No incluido|Enumeración||
|χ² de bondad de ajuste|w de Cohen y residuos|No lo da|No lo da|No incluido|Fórmula||
|Tablas de contingencia|χ² de Pearson, G² y corrección de Yates|Coincide|Coincide|Preparado (PSPP coincide)|stats||
|Tablas de contingencia|Exacta de Fisher|Coincide|Coincide|Preparado (PSPP coincide)|stats|JASP, solo en 2 × 2.|
|Tablas de contingencia|Fisher mid-p|No lo da|No lo da|No incluido|Enumeración||
|Tablas de contingencia|Lineal por lineal|Sin comparar|No lo da|Preparado (PSPP coincide)|coin, fórmula||
|Tablas de contingencia|Porcentajes y frecuencias esperadas|Coincide|Coincide|Preparado (PSPP coincide)|stats||
|Tablas de contingencia|Residuos tipificados y corregidos|Coincide|Coincide|Preparado (PSPP coincide)|stats||
|Tablas de contingencia|φ, V de Cramér y C|Coincide|Coincide|Preparado (PSPP coincide)|Fórmula||
|Tablas de contingencia|V corregida|No lo da|No lo da|No incluido|Fórmula (Bergsma)||
|Tablas de contingencia|Gamma y su IC|Coincide|Coincide|Preparado (PSPP coincide)|Fórmula||
|Tablas de contingencia|Tau-b|Coincide|Coincide|Preparado (PSPP coincide)|Fórmula|El valor coincide; el p de jamovi y JASP usa otro ET (,471 y ,478). El de COMET es el de PSPP.|
|Tablas de contingencia|Tau-c y d de Somers|No lo da|No lo da|Preparado (PSPP coincide)|Fórmula||
|Tablas de contingencia|OR, RR y diferencia de riesgos, con IC|Coincide|Coincide|Preparado (PSPP coincide)|Fórmula|JASP, solo OR. PSPP, OR y RR.|
|Tablas de contingencia|Mantel-Haenszel|No lo da|No lo da|Preparado|stats||
|Tablas de contingencia|IC de Newcombe|No lo da|No lo da|No incluido|Fórmula||
|McNemar y Cochran|McNemar, con y sin corrección, y exacta|Coincide|No lo da|Preparado|stats||
|McNemar y Cochran|McNemar mid-p|No lo da|No lo da|No incluido|Fórmula||
|McNemar y Cochran|Bowker|Difiere (nota)|No lo da|No incluido|stats|Con casillas simétricas vacías, jamovi y R no dan resultado; COMET las omite y resta sus *gl*.|
|McNemar y Cochran|Q de Cochran|No lo da|No lo da|Preparado (PSPP coincide)|Fórmula||
|Fiabilidad y análisis de ítems|α, α sin el ítem e ítem-resto|Coincide|Coincide|Preparado (PSPP coincide)|psych||
|Fiabilidad y análisis de ítems|IC de α (Feldt)|No lo da|Difiere (nota)|Preparado|psych|JASP usa el IC asintótico (,665-,796 frente a ,661-,791).|
|Fiabilidad y análisis de ítems|ω total|Coincide con minres|Coincide|Preparado|psych, semTools|Desde la 0.2.8, AFC de un factor, como JASP (,7332); minres, como jamovi (,7308), es una opción.|
|Fiabilidad y análisis de ítems|ω sin el ítem|Coincide con minres|Coincide|No incluido|psych||
|Fiabilidad y análisis de ítems|λ2, λ6 y mitades|No lo da|Coincide|Preparado|psych|JASP, solo λ2 y mitades.|
|Fiabilidad y análisis de ítems|α ordinal, KR-20, índice D y distractores|No lo da|No lo da|No incluido|psych, a mano||
|Fiabilidad y análisis de ítems|Baremos|No lo da|No lo da|No incluido|Fórmula||
|Acuerdo entre jueces|Kappa de Cohen y ponderada, con IC|No lo da|Coincide|Preparado (PSPP coincide)|psych, irr|PSPP, sin ponderar.|
|Acuerdo entre jueces|Kappa de Fleiss|No lo da|Coincide|No incluido|irr y Fleiss (1971)|El IC de COMET es bootstrap y el de JASP, asintótico. SPSS lo da en sus menús.|
|Acuerdo entre jueces|α de Krippendorff|No lo da|Difiere (nota)|No incluido|Krippendorff (2011), irr|COMET ,5697 y JASP ,5692: COMET aplica la fórmula de Krippendorff completa.|
|Acuerdo entre jueces|CCI de una medida y promedio, tres modelos|No lo da|Coincide|Preparado|psych, irr|El IC de CCI(A,k) de psych e irr no es el mismo; COMET coincide con JASP. Si los jueces apenas difieren, el CCI de consistencia cambia (,883 y ,884): JASP fija en 0 la varianza de los jueces.|
|Acuerdo entre jueces|W de Kendall|No lo da|No lo da|Preparado|irr||
|Análisis factorial exploratorio|KMO y esfericidad de Bartlett|Coincide|Coincide|Preparado|psych||
|Análisis factorial exploratorio|Cargas (ML, oblimin)|Coincide|Coincide|Preparado|lavaan, psych|COMET usa lavaan: diferencias en la quinta cifra.|
|Análisis factorial exploratorio|Cargas (varimax)|Difiere (nota)|Difiere (nota)|Preparado|lavaan|Diferencias en la tercera cifra. jamovi y JASP paran de rotar antes; COMET coincide con R al exigir más precisión.|
|Análisis factorial exploratorio|Cargas (promax)|Difiere (nota)|Difiere (nota)|Preparado|stats|jamovi y JASP difieren en la segunda o tercera cifra; COMET coincide con R.|
|Análisis factorial exploratorio|Cargas (ULS)|Difiere (nota)|Sin comparar (es minres)|Preparado|lavaan||
|Análisis factorial exploratorio|χ², CFI, TLI y RMSEA|Coincide (nota)|Coincide (nota)|Preparado|lavaan, factanal|Desde la 0.2.8, con la corrección de Bartlett. χ², *p* y CFI, iguales; en TLI y RMSEA, psych (que usan jamovi y JASP) aplica otra constante y difieren en la tercera cifra.|
|Análisis factorial exploratorio|Bifactor, target, geomín|No lo da|No lo da|No incluido|psych, GPArotation||
|Análisis factorial exploratorio|Varianza explicada|Coincide|Coincide|Preparado|lavaan||
|Análisis factorial exploratorio|Regularizado y ECFA|No lo da|No lo da|No incluido|Condiciones KKT, simulación||
|Análisis factorial confirmatorio|χ², CFI, TLI, RMSEA (ML)|Coincide|Coincide|No incluido|lavaan|jamovi y JASP también usan lavaan. SPSS no lo da (haría falta AMOS).|
|Análisis factorial confirmatorio|AIC, BIC y SRMR|Difiere (nota)|Difiere (nota)|No incluido|lavaan|jamovi y JASP modelan también las medias; con FIML, que las modela en COMET, coinciden.|
|Análisis factorial confirmatorio|Cargas, covarianzas y comunalidades|Coincide|Coincide|No incluido|lavaan|Con la escala fijada de otra forma; la solución estandarizada es la misma.|
|Análisis factorial confirmatorio|Índices de modificación|Coincide|Coincide|No incluido|lavaan||
|Análisis factorial confirmatorio|MLR|No lo da|Coincide|No incluido|lavaan|CFI y RMSEA cambian en la quinta cifra.|
|Análisis factorial confirmatorio|FIML|Coincide|Coincide|No incluido|lavaan||
|Análisis factorial confirmatorio|Ítems ordinales (WLSMV, ULSMV)|No lo da|Coincide|No incluido|lavaan|χ², *p*, SRMR y correlaciones, iguales. CFI, TLI y RMSEA: COMET da los robustos y JASP los escalados (en COMET, opción desde la 0.2.8).|
|Análisis factorial confirmatorio|Invarianza|No lo da|Coincide|No incluido|lavaan|Comparado el modelo escalar.|
|Análisis factorial confirmatorio|ω de cada factor|No lo da|Difiere (nota)|No incluido|semTools|JASP divide por la varianza observada y COMET por la del modelo.|
|Análisis factorial confirmatorio|H, FDI, bifactor y segundo orden|No lo da|Coincide (segundo orden)|No incluido|semTools, fórmulas|JASP no da H, FDI ni los índices bifactor.|
|Dimensionalidad|Análisis paralelo|Sin comparar|Sin comparar|No incluido|EFAtools||
|Dimensionalidad|MAP, EKC, Hull, CD, EGA|No lo da|No lo da|No incluido|psych, EFAtools, EGAnet||
|Modelos mixtos|Coeficientes, *ET*, *gl* de Satterthwaite, *t*, *F*|Coincide|Coincide|No incluido|lme4, lmerTest|0.2.9. Diez modelos de dos niveles (GAMLj 3.6.3) y cinco de JASP, con y sin pendientes, correlaciones e interacción entre niveles.|
|Modelos mixtos|Varianzas, correlaciones y CCI|Coincide|Coincide|No incluido|lme4||
|Modelos mixtos|Razón de verosimilitudes de los efectos aleatorios|Coincide (χ²)|No lo da|No incluido|lmerTest|El *p* de COMET está corregido (mezcla de χ²); el de jamovi, no.|
|Modelos mixtos|*R*² marginal y condicional|Coincide (nota)|No lo da|No incluido|Fórmulas|Con pendientes no correlacionadas, GAMLj no cuenta la varianza de las pendientes; COMET sí.|
|Modelos mixtos|AIC y BIC|Coincide (nota)|Coincide (nota)|No incluido|lme4|COMET los da con ML y, en una nota, con REML, que son los de jamovi y JASP. Con REML y factores dependen de su codificación.|
|Modelos mixtos|Medias marginales y contrastes|Sin comparar|Coincide (nota)|No incluido|emmeans|JASP usa la normal en los IC y contrastes; COMET, la *t* con sus grados de libertad.|
|Modelos mixtos|Kenward-Roger, tres niveles, cruzadas, binomial|Sin comparar|Sin comparar|No incluido|lme4, pbkrtest||
|Modelos mixtos|Binomial negativa, exceso de ceros, gamma, beta y beta ordenada|Sin comparar|No lo da|No incluido|Simulación (glmmTMB)|Recuperación de parámetros conocidos.|
|SEM|Regresiones, efectos indirectos, multigrupo, moderación|No lo da|Sin comparar|No incluido|lavaan, semTools|JASP tiene módulo de SEM, también con lavaan.|
|Gráficos|Todos|Sin comparar|Sin comparar|No incluido|Revisión visual||
