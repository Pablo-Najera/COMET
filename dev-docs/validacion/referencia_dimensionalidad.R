# Valores de referencia para el Análisis de la dimensionalidad de COMET
# =====================================================================
#
# Para ejecutar en un ordenador con acceso a CRAN (en el entorno de Claude no
# están EFAtools ni EGAnet). Compara los métodos programados en COMET con los
# de los paquetes de referencia, con los mismos datos.
#
# Requisitos:
#   install.packages(c("EFAtools", "EGAnet", "psych"))
#   COMET instalado desde la rama de trabajo (ZIP de GitHub):
#     remotes::install_local("Comet-esqueleto.zip")  # o devtools::install()
#
# Uso: abrir este archivo en la carpeta del repositorio y ejecutarlo entero
# (source). Al final imprime una tabla; basta con copiarla y enviarla.

library(comet)
library(EFAtools)
library(EGAnet)

ruta <- file.path("tests", "testthat", "fixtures", "dim_sim.csv")
datos <- list(
  simulados = as.matrix(read.csv(ruta)),
  ejemplo = {
    d <- comet:::analysis_data(comet::example_dataset())
    as.matrix(na.omit(d[paste0("item", 1:6)]))
  }
)

fila <- function(conjunto, metodo, comet, referencia, nota = "")
  data.frame(conjunto, metodo, comet = paste(comet, collapse = " "), referencia = paste(referencia, collapse = " "), nota)

res <- list()
# Cada comparación por separado: si una falla, se anota el error y se sigue.
seguro <- function(nm, metodo, expr) tryCatch(expr, error = function(e) list(fila(nm, metodo, "ERROR", conditionMessage(e))))
num <- function(x) suppressWarnings(as.numeric(unlist(x)))
for (nm in names(datos)) {
  X <- datos[[nm]]
  n <- nrow(X); R <- cor(X)

  # Empirical Kaiser criterion
  ek_c <- comet:::ekc(R, n)
  ek_r <- tryCatch(EFAtools::EKC(R, N = n), error = function(e) NULL)
  res <- c(res, seguro(nm, "?", list(fila(nm, "EKC (n)", ek_c$n, ek_r$n_factors))))
  res <- c(res, seguro(nm, "?", list(fila(nm, "EKC (referencias)", round(ek_c$ref[1:4], 4), round(num(ek_r$references)[1:4], 4)))))

  # Hull (CAF con ULS y CFI con ML)
  h1 <- comet:::hull_method(R, n, 5, "caf")
  h1r <- tryCatch(EFAtools::HULL(R, N = n, method = "ULS", gof = "CAF", n_fac_max = 5), error = function(e) NULL)
  res <- c(res, seguro(nm, "?", list(fila(nm, "Hull CAF (n)", h1$n, h1r$n_fac_CAF))))
  res <- c(res, seguro(nm, "?", list(fila(nm, "Hull CAF (ajuste)", round(h1$table$f, 4), round(num(h1r$solutions_CAF[, "CAF"]), 4)))))
  h2 <- comet:::hull_method(R, n, 5, "cfi")
  h2r <- tryCatch(EFAtools::HULL(R, N = n, method = "ML", gof = "CFI", n_fac_max = 5), error = function(e) NULL)
  res <- c(res, seguro(nm, "?", list(fila(nm, "Hull CFI (n)", h2$n, h2r$n_fac_CFI))))

  # Comparison data (aleatorio: el número debería coincidir casi siempre)
  set.seed(1)
  cd_c <- comet:::comparison_data(X, 5)
  set.seed(1)
  cd_r <- tryCatch(EFAtools::CD(X, n_factors_max = 5, N_pop = 10000, N_samples = 500, alpha = .30), error = function(e) NULL)
  res <- c(res, seguro(nm, "?", list(fila(nm, "Comparison data (n)", cd_c$n, cd_r$n_factors, "aleatorio"))))

  # Análisis paralelo con datos normales (aleatorio; se comparan las referencias)
  set.seed(1)
  pa_c <- comet:::parallel_analysis(X, R, "pearson", "components", "mean", 1000, "normal")
  pa_r <- tryCatch(EFAtools::PARALLEL(X, eigen_type = "PCA", n_datasets = 1000, decision_rule = "means"), error = function(e) NULL)
  res <- c(res, seguro(nm, "?", list(fila(nm, "PA componentes, media (n)", pa_c$n, pa_r$n_fac_PCA, "aleatorio"))))
  res <- c(res, seguro(nm, "?", list(fila(nm, "PA componentes, media (ref.)", round(pa_c$ref[1:3], 3), round(num(pa_r$eigenvalues_PCA[1:3, 2]), 3), "aleatorio"))))

  # EGA: red (lazo gráfico con EBIC) y dimensiones
  net_c <- comet:::ebic_glasso(R, n)$network
  net_r <- tryCatch(EGAnet::EBICglasso.qgraph(R, n = n), error = function(e) NULL)
  res <- c(res, seguro(nm, "?", list(fila(nm, "EGA: máx. diferencia en la red", signif(max(abs(net_c - net_r)), 3), 0))))
  for (alg in c("walktrap", "louvain")) {
    e_c <- comet:::ega(R, n, alg)
    e_r <- tryCatch(EGAnet::EGA(X, corr = "pearson", model = "glasso", algorithm = alg, uni.method = "louvain", plot.EGA = FALSE), error = function(e) NULL)
    res <- c(res, seguro(nm, "?", list(fila(nm, paste("EGA", alg, "(dimensiones)"), e_c$membership, e_r$wc))))
  }

  # bootEGA (aleatorio: estabilidad aproximada)
  e_c <- comet:::ega(R, n)
  set.seed(1)
  b_c <- comet:::boot_ega(X, R, "pearson", e_c$membership, 500, "parametric")
  b_r <- tryCatch(EGAnet::bootEGA(X, iter = 500, corr = "pearson", type = "parametric", plot.itemStability = FALSE,
                                  plot.typicalStructure = FALSE, seed = 1, verbose = FALSE), error = function(e) NULL)
  res <- c(res, seguro(nm, "?", list(fila(nm, "bootEGA (mediana)", median(b_c$dims), b_r$summary.table$median.dim, "aleatorio"))))
  st_r <- tryCatch(EGAnet::itemStability(b_r, IS.plot = FALSE), error = function(e) NULL)
  res[[length(res) + 1]] <- fila(nm, "bootEGA (estabilidad)", round(b_c$stability, 2),
                                 round(apply(as.matrix(st_r$item.stability$empirical.dimensions), 1, max), 2), "aleatorio")
}
tabla <- do.call(rbind, res)
options(width = 200)
print(tabla, right = FALSE)
cat("\nVersiones:", paste0("EFAtools ", packageVersion("EFAtools"), ", EGAnet ", packageVersion("EGAnet"),
                          ", R ", getRversion()), "\n")
