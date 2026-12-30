# Psicometría: utilidades comunes ---------------------------------------------------
#
# Funciones que comparten el análisis de ítems, la fiabilidad y los baremos:
# puntuaciones numéricas de los ítems, ítems inversos, subescalas y
# coeficientes de fiabilidad.
#
# Fórmulas y referencias:
# - α de Cronbach con la matriz de covarianzas; IC de Feldt (1965):
#   1 − (1 − α) F, con F de gl n − 1 y (n − 1)(k − 1) (como psych::alpha).
# - α ordinal (Zumbo, Gadermann y Zeisser, 2007): α estandarizado con la
#   matriz de correlaciones policóricas (psych::polychoric).
# - ω total (McDonald, 1999) de un modelo de un factor (minres, psych::fa),
#   como psych::omega: (ΣR − Σu²) / ΣR.
# - λ2 y λ6 de Guttman (1945) con la matriz de covarianzas; λ6 con la
#   correlación múltiple al cuadrado de cada ítem con el resto.
# - Dos mitades (ítems impares y pares): Spearman-Brown, 2r / (1 + r), y
#   Guttman (Rulon), 2 [1 − (s²₁ + s²₂) / s²ₓ].
# - α estratificado (Cronbach, Schönemann y McKie, 1965):
#   1 − Σ s²ₛ (1 − αₛ) / s²ₓ.

# Puntuación numérica de una variable. Las categóricas toman sus códigos si
# son numéricos (de las etiquetas o de los valores definidos) y, si no, su
# orden (1, 2...).
item_scores <- function(x, info = NULL) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- as.factor(x)
  lv <- levels(x)
  num <- suppressWarnings(as.numeric(lv))
  if (anyNA(num) && !is.null(info) && is.data.frame(info$values) && nrow(info$values)) {
    code <- suppressWarnings(as.numeric(info$values$value[match(lv, info$values$label)]))
    # Categorías sin etiqueta: su nivel es el propio código.
    code[is.na(code)] <- num[is.na(code)]
    if (!anyNA(code)) num <- code
  }
  if (anyNA(num)) num <- seq_along(lv)
  num[as.integer(x)]
}

item_matrix <- function(data, items, ds = NULL) {
  X <- vapply(items, function(v) item_scores(data[[v]], if (!is.null(ds)) ds$vars[[v]]), numeric(nrow(data)))
  if (is.null(dim(X))) X <- matrix(X, nrow = nrow(data))
  colnames(X) <- items
  X
}

# Comprueba las subescalas y les asigna letras (a, b, c...). Sin subescalas,
# una sola escala con todos los ítems. Devuelve list(subs, multi) o
# list(error).
check_subscales <- function(subs, items, lang) {
  T <- function(es, en) if (lang == "es") es else en
  if (!length(subs)) return(list(subs = list(list(name = "", items = items, letter = "")), multi = FALSE))
  nm <- vapply(subs, `[[`, "", "name")
  err <- function(es, en) list(error = T(es, en))
  if (any(!nzchar(nm))) return(err("Escribe el nombre de todas las subescalas.", "Write the name of every subscale."))
  if (anyDuplicated(nm)) return(err("Los nombres de las subescalas deben ser distintos.", "Subscale names must be different."))
  # Un ítem puede estar en varias subescalas (no todos son unidimensionales).
  assigned <- unlist(lapply(subs, `[[`, "items"))
  miss <- setdiff(items, assigned)
  if (length(miss)) return(err(paste0("Asigna cada \u00edtem a una subescala. Sin asignar: ", paste(miss, collapse = ", "), "."),
                               paste0("Assign every item to a subscale. Unassigned: ", paste(miss, collapse = ", "), ".")))
  for (i in seq_along(subs)) {
    subs[[i]]$items <- items[items %in% subs[[i]]$items]
    subs[[i]]$letter <- letters[i]
  }
  small <- nm[vapply(subs, function(s) length(s$items) < 2, TRUE)]
  if (length(small)) return(err(paste0("Cada subescala necesita al menos dos \u00edtems: ", paste(small, collapse = ", "), "."),
                                paste0("Each subscale needs at least two items: ", paste(small, collapse = ", "), ".")))
  shared <- unique(assigned[duplicated(assigned)])
  list(subs = subs, multi = TRUE, shared = items[items %in% shared])
}

# Nombre del ítem con la letra de su subescala (o de sus subescalas) en
# superíndice.
item_label <- function(items, sc) {
  if (!sc$multi) return(items)
  let <- vapply(items, function(v) paste(vapply(Filter(function(s) v %in% s$items, sc$subs), `[[`, "", "letter"), collapse = ","), "")
  paste0(items, "^", let, "^")
}

subscale_note <- function(sc, lang) {
  if (!sc$multi) return(NULL)
  c(paste0(vapply(sc$subs, function(s) paste0("^", s$letter, "^ ", s$name, "."), ""), collapse = " "),
    if (length(sc$shared)) if (lang == "es") paste0("\u00cdtems en varias subescalas: ", paste(sc$shared, collapse = ", "), ".")
                           else paste0("Items in several subscales: ", paste(sc$shared, collapse = ", "), "."))
}

# Invierte los ítems elegidos: mínimo + máximo − x.
reverse_matrix <- function(X, reversed, lo, hi) {
  for (v in intersect(reversed, colnames(X))) X[, v] <- lo + hi - X[, v]
  X
}

# Mínimo y máximo de la escala de respuesta (los indicados o los observados).
scale_range <- function(X, lo, hi) {
  c(if (is.finite(lo)) lo else min(X, na.rm = TRUE), if (is.finite(hi)) hi else max(X, na.rm = TRUE))
}

# Coeficientes --------------------------------------------------------------------------

rel_alpha <- function(S) {
  k <- ncol(S)
  if (k < 2) return(NA_real_)
  k / (k - 1) * (1 - sum(diag(S)) / sum(S))
}

feldt_ci <- function(a, n, k, level) {
  q <- stats::qf(c((1 + level) / 2, (1 - level) / 2), n - 1, (n - 1) * (k - 1))
  1 - (1 - a) * q
}

rel_lambda2 <- function(S) {
  k <- ncol(S); vt <- sum(S)
  off <- S; diag(off) <- 0
  (vt - sum(diag(S))) / vt + sqrt(k / (k - 1) * sum(off^2)) / vt
}

rel_lambda6 <- function(S) {
  R <- stats::cov2cor(S)
  smc <- tryCatch(1 - 1 / diag(solve(R)), error = function(e) rep(NA_real_, ncol(S)))
  1 - sum(diag(S) * (1 - smc)) / sum(S)
}

rel_split <- function(X) {
  odd <- rowSums(X[, seq(1, ncol(X), 2), drop = FALSE])
  even <- rowSums(X[, seq(2, ncol(X), 2), drop = FALSE])
  r <- stats::cor(odd, even)
  c(r = r, sb = 2 * r / (1 + r), guttman = 2 * (1 - (stats::var(odd) + stats::var(even)) / stats::var(odd + even)))
}

rel_mean_r <- function(X) {
  R <- stats::cor(X)
  mean(R[lower.tri(R)])
}

# ω total de un modelo de un factor.
#   "cfa"     cargas sin estandarizar de máxima verosimilitud (el AFC de un
#             factor): fiabilidad de la suma de los ítems tal como están, la
#             misma puntuación a la que se refiere α (Flora, 2020).
#   "minres"  mínimos residuos con la matriz de correlaciones, como
#             psych::omega y jamovi: fiabilidad de la suma de los ítems
#             tipificados.
rel_omega <- function(X, method = "cfa") {
  if (ncol(X) < 3) return(NA_real_)
  R <- stats::cor(X)
  if (identical(method, "cfa")) {
    # ML no depende de la escala: se estima con correlaciones y se pasa a la
    # métrica de los ítems con sus desviaciones típicas.
    f <- tryCatch(suppressWarnings(stats::factanal(covmat = R, factors = 1, n.obs = nrow(X), rotation = "none",
                                                   control = list(nstart = 3, opt = list(factr = 1e2)))), error = function(e) NULL)
    if (is.null(f) || !isTRUE(f$converged)) return(NA_real_)
    u2 <- unname(f$uniquenesses)
    if (any(!is.finite(u2)) || any(u2 <= .005 + 1e-6)) return(NA_real_)   # solución impropia
    s <- apply(X, 2, stats::sd)
    common <- sum(f$loadings[, 1] * s)^2
    return(common / (common + sum(u2 * s^2)))
  }
  f <- tryCatch(suppressWarnings(suppressMessages(
    psych::fa(R, nfactors = 1, fm = "minres", rotate = "none", n.obs = nrow(X), warnings = FALSE))),
    error = function(e) NULL)
  if (is.null(f)) return(NA_real_)
  u2 <- f$uniquenesses
  if (any(!is.finite(u2)) || any(u2 < 0)) return(NA_real_)
  (sum(R) - sum(u2)) / sum(R)
}

rel_alpha_ordinal <- function(X) {
  R <- tryCatch(suppressWarnings(suppressMessages(psych::polychoric(X, correct = 0, progress = FALSE)$rho)),
                error = function(e) NULL)
  if (is.null(R)) return(NA_real_)
  k <- ncol(R)
  k / (k - 1) * (1 - k / sum(R))
}

# Correlación ítem-resto y α si se elimina el ítem.
item_rest <- function(X) vapply(seq_len(ncol(X)), function(j) {
  rest <- rowSums(X[, -j, drop = FALSE])
  if (stats::sd(X[, j]) == 0 || stats::sd(rest) == 0) NA_real_ else stats::cor(X[, j], rest)
}, 0)

alpha_drop <- function(S) vapply(seq_len(ncol(S)), function(j) if (ncol(S) > 2) rel_alpha(S[-j, -j, drop = FALSE]) else NA_real_, 0)

omega_drop <- function(X, method = "cfa") vapply(seq_len(ncol(X)), function(j) if (ncol(X) > 3) rel_omega(X[, -j, drop = FALSE], method) else NA_real_, 0)

# Grupos extremos: el 27 % de los casos con puntuación total más alta y más
# baja (Kelley, 1939). Los casos empatados en el límite entran todos con el
# mismo peso fraccional, de modo que cada grupo pesa exactamente el 27 % y el
# resultado no depende del orden de las filas. Devuelve los pesos (0 a 1).
extreme_groups <- function(total, pct = .27) {
  n <- length(total)
  G <- max(1, pct * n)
  side <- function(x) {
    w <- numeric(n)
    o <- order(x, decreasing = TRUE)
    t <- x[o][ceiling(G)]
    above <- x > t
    tied <- x == t
    w[above] <- 1
    w[tied] <- (G - sum(above)) / sum(tied)
    w
  }
  list(high = side(total), low = side(-total), g = G)
}

# Media ponderada de cada columna (o de un vector) con los pesos de un grupo.
group_mean <- function(X, w) if (is.matrix(X)) colSums(X * w) / sum(w) else sum(X * w) / sum(w)

# Opciones comunes de los análisis de psicometría -------------------------------------

psy_reverse_options <- function(L) list(
  opt_pick("reversed", L("\u00cdtems inversos", "Reversed items"), of = "items",
           choices = function(values) as.character(values$items),
           placeholder = L("Elige los \u00edtems que se invierten\u2026", "Choose the items to reverse\u2026"),
           help = L(paste("Se invierten como m\u00ednimo + m\u00e1ximo \u2212 respuesta, con el m\u00ednimo y el m\u00e1ximo de la escala",
                          "de respuesta (si se dejan en blanco, los observados en todos los \u00edtems)."),
                    paste("They are reversed as minimum + maximum \u2212 response, with the minimum and maximum of the response",
                          "scale (if left blank, those observed across all items)."))),
  opt_number("scale_min", L("M\u00ednimo de la escala", "Scale minimum"), NA, step = 1),
  opt_number("scale_max", L("M\u00e1ximo de la escala", "Scale maximum"), NA, step = 1)
)

psy_subscales_option <- function(L) opt_subscales(
  "subscales", L("Subescalas", "Subscales"), of = "items",
  help = L(paste("Vac\u00edo: una sola escala con todos los \u00edtems. Si se definen subescalas, cada \u00edtem debe estar en una;",
                 "los estad\u00edsticos que dependen de la puntuaci\u00f3n se calculan dentro de cada subescala."),
           paste("Empty: a single scale with all items. If subscales are defined, each item must belong to one;",
                 "score-dependent statistics are computed within each subscale.")))

# Nombre válido para una variable guardada a partir del nombre de una subescala.
save_name <- function(x) {
  x <- iconv(tolower(x), to = "ASCII//TRANSLIT")
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  if (!nzchar(x) || grepl("^[0-9]", x)) x <- paste0("s_", x)
  x
}
