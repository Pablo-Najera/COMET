# Modelos mixtos: estructura de los datos y del modelo ---------------------------------
#
# La opción `design` guarda solo lo que el usuario cambia respecto a lo que se
# detecta en los datos o al valor por defecto, como una lista de registros
# list(k, a, b, v):
#
#   in     a = agrupación, v = agrupación en la que está anidada ("" = cruzada)
#   level  a = VI, v = agrupación de cuyo nivel es ("" = la observación)
#   int    a = agrupación, v = interceptos aleatorios (TRUE por defecto)
#   slope  a = agrupación, b = VI o interacción, v = pendiente aleatoria
#   cor    a = agrupación, v = correlación entre interceptos y pendientes (TRUE)
#   main   a = VI de una agrupación, v = explica el intercepto (TRUE)
#   mod    a = VI de una agrupación, b = VI: explica la pendiente de b
#   center a = VI, v = "none", "grand" o "group"; b = agrupación, con "group"
#   means  a = VI, v = añadir la media del grupo como predictor
#
# mixed_layout() deduce de los datos la estructura (qué agrupación está dentro
# de cuál, de qué nivel es cada VI y qué pendientes son posibles) y
# mixed_spec() la convierte en los términos del modelo.

mixed_keys <- c("in", "level", "int", "slope", "cor", "main", "mod", "center", "means")
mixed_times <- " \u00d7 "

mixed_get <- function(design, k, a, b = NULL, default = NULL) {
  for (r in design) if (r$k == k && r$a == a && (is.null(b) || identical(r$b, b))) return(r$v)
  default
}

mixed_rec <- function(k, a, v, b = "") list(k = k, a = a, b = b, v = v)

# Quita los registros mal formados o de variables que ya no están.
normalize_mixed <- function(v, values = NULL) {
  if (is.character(v)) v <- tryCatch(jsonlite::fromJSON(v, simplifyVector = FALSE), error = function(e) list())
  if (!is.list(v) || !length(v)) return(list())
  cl <- values$cluster; vi <- c(values$factors, values$covariates)
  terms_ok <- function(x) !length(vi) || all(strsplit(x, mixed_times, fixed = TRUE)[[1]] %in% vi)
  seen <- character(0); out <- list()
  # El último registro de cada elemento es el que vale.
  for (r in rev(v)) {
    if (!is.list(r) || length(r$k) != 1 || !r$k %in% mixed_keys || length(r$a) != 1 || length(r$v) != 1) next
    r <- list(k = r$k, a = as.character(r$a), b = as.character(r$b %||% ""), v = r$v)
    if (length(r$b) != 1) next
    if (!is.null(values)) {
      if (r$k %in% c("in", "int", "slope", "cor") && !r$a %in% cl) next
      if (r$k %in% c("level", "main", "mod", "center", "means") && !r$a %in% vi) next
      if (r$k %in% c("in", "level") && nzchar(r$v) && !r$v %in% cl) next
      if (r$k %in% c("slope", "mod") && !terms_ok(r$b)) next
      if (r$k == "center" && nzchar(r$b) && !r$b %in% cl) next
    }
    if (r$k %in% c("int", "slope", "cor", "main", "mod", "means")) r$v <- isTRUE(as.logical(r$v))
    id <- paste(r$k, r$a, if (r$k %in% c("slope", "mod")) r$b, sep = "\r")
    if (id %in% seen) next
    seen <- c(seen, id)
    out <- c(list(r), out)
  }
  out
}

mixed_json <- function(v) as.character(jsonlite::toJSON(if (length(v)) v else list(), auto_unbox = TRUE))

mixed_error <- function(es, en) stop(errorCondition(es, class = "comet_mixed_error", text = list(es = es, en = en)))

# Nº de parejas distintas de dos vectores de códigos enteros.
n_pairs <- function(a, b) length(unique(as.double(a) * (max(b) + 1) + b))
codes <- function(x) { f <- as.integer(factor(x, exclude = NULL)); f }

# Estructura de las agrupaciones y nivel de las VI. `d`: casos completos.
mixed_layout <- function(d, clusters, preds, design = list()) {
  raw <- lapply(stats::setNames(clusters, clusters), function(g) codes(as.character(d[[g]])))
  nl <- vapply(raw, function(x) length(unique(x)), 0L)
  one <- clusters[nl < 2]
  if (length(one)) mixed_error(sprintf("La variable de agrupaci\u00f3n %s tiene un solo grupo con datos.", one[1]),
                               sprintf("The grouping variable %s has only one group with data.", one[1]))
  nested <- function(a, b) n_pairs(raw[[a]], raw[[b]]) == nl[[a]]
  for (a in clusters) for (b in clusters) if (a < b && nl[[a]] == nl[[b]] && nested(a, b))
    mixed_error(sprintf("Las variables de agrupaci\u00f3n %s y %s forman los mismos grupos: deja solo una.", a, b),
                sprintf("The grouping variables %s and %s define the same groups: keep only one.", a, b))
  # Agrupación en la que está anidada cada una: la elegida o la más próxima.
  parent <- stats::setNames(rep(NA_character_, length(clusters)), clusters)
  chosen <- character(0)
  up <- function(g) { out <- character(0); while (!is.na(parent[[g]]) && !parent[[g]] %in% out) { g <- parent[[g]]; out <- c(out, g) }; out }
  for (a in clusters) {
    v <- mixed_get(design, "in", a)
    if (is.null(v)) next
    if (!nzchar(v)) { chosen <- c(chosen, a); next }
    if (v %in% clusters && v != a && !a %in% c(v, up(v))) { parent[[a]] <- v; chosen <- c(chosen, a) }
  }
  # Con identificadores repetidos, el grupo es la combinación con la agrupación en la que está.
  full <- function(g) { p <- parent[[g]]; if (is.na(p) || nested(g, p)) raw[[g]] else codes(paste(full(p), raw[[g]])) }
  comb <- lapply(raw, identity)
  for (a in chosen) comb[[a]] <- full(a)
  nc <- vapply(comb, function(x) length(unique(x)), 0L)
  for (a in setdiff(clusters, chosen)) {
    cand <- Filter(function(b) b != a && nc[[b]] < nc[[a]] && n_pairs(comb[[a]], comb[[b]]) == nc[[a]] && !a %in% up(b), clusters)
    if (length(cand)) parent[[a]] <- cand[which.max(nc[cand])]
  }
  # Grupos: con identificadores repetidos, cada combinación es un grupo.
  eff <- list()
  make <- function(g) {
    if (!is.null(eff[[g]])) return(invisible())
    p <- parent[[g]]
    if (is.na(p)) { eff[[g]] <<- factor(as.character(d[[g]]), levels = unique(as.character(d[[g]]))); return(invisible()) }
    make(p)
    lab <- if (nested(g, p)) as.character(d[[g]]) else paste(as.character(eff[[p]]), as.character(d[[g]]), sep = " / ")
    eff[[g]] <<- factor(lab, levels = unique(lab))
  }
  for (g in clusters) make(g)
  eff <- eff[clusters]
  n <- vapply(eff, nlevels, 0L)
  # Cadena principal (la más larga; a igualdad, la de más grupos) y cruzadas.
  depth <- vapply(clusters, function(g) length(up(g)), 0L)
  chain <- character(0)
  if (length(clusters)) {
    leaf <- clusters[order(-depth, -n[clusters])][1]
    chain <- rev(c(leaf, up(leaf)))
  }
  crossed <- setdiff(clusters, chain)
  crossed <- crossed[order(depth[crossed])]
  if (length(chain) > 4)
    mixed_error("Hay m\u00e1s de 5 niveles (contando el de la observaci\u00f3n): quita alguna variable de agrupaci\u00f3n.",
                "There are more than 5 levels (counting the observation level): remove a grouping variable.")
  if (length(crossed) > 3)
    mixed_error("Hay m\u00e1s de 3 agrupaciones cruzadas: quita alguna variable de agrupaci\u00f3n.",
                "There are more than 3 crossed groupings: remove a grouping variable.")
  groups <- lapply(stats::setNames(clusters, clusters), function(g) {
    # Cruce que podría ser un identificador repetido, y anidamiento con pocas excepciones.
    others <- setdiff(clusters, c(g, up(g)))
    others <- Filter(function(b) !g %in% up(b) && !nested(b, g), others)
    ask <- if (!g %in% chosen) Filter(function(b) nl[[g]] <= nl[[b]] || g %in% crossed, others)
    ask <- Filter(function(b) !b %in% chosen || !g %in% chosen, ask)
    ask <- c(intersect(ask, chain), setdiff(ask, chain))
    near <- NULL
    if (!g %in% chosen) for (b in others) if (nl[[b]] < nl[[g]] && nl[[g]] >= 5) {
      k <- tapply(raw[[b]], raw[[g]], function(z) length(unique(z)))
      bad <- sum(k > 1)
      if (bad > 0 && bad <= max(1, floor(.1 * nl[[g]]))) {
        who <- as.character(d[[g]])[match(as.integer(names(k)[k > 1]), raw[[g]])]
        near <- list(other = b, who = who)
      }
    }
    if (!is.null(near)) ask <- NULL
    size <- as.vector(table(eff[[g]]))
    list(name = g, n = n[[g]], parent = if (is.na(parent[[g]])) NULL else parent[[g]], up = up(g), chosen = g %in% chosen, can = Filter(function(b) b != g && !g %in% up(b) && !nested(b, g), clusters),
         main = g %in% chain, ask = utils::head(ask, 1), near = near, size = size,
         repeated = !is.na(parent[[g]]) && !nested(g, parent[[g]]))
  })
  # Nivel de cada VI.
  gcode <- lapply(eff, as.integer)
  vi <- lapply(stats::setNames(preds, preds), function(x) {
    cx <- codes(d[[x]])
    varies <- vapply(clusters, function(g) n_pairs(gcode[[g]], cx) > n[[g]], TRUE)
    const <- clusters[!varies]
    lev <- if (length(const)) const[which.min(n[const])] else ""
    near <- NULL
    if (!nzchar(lev)) for (g in clusters[order(n[clusters])]) if (n[[g]] >= 5) {
      k <- tapply(cx, gcode[[g]], function(z) length(unique(z)))
      if (sum(k > 1) <= max(1, floor(.05 * n[[g]])) && any(as.vector(table(eff[[g]])) > 1)) {
        near <- list(group = g, who = levels(eff[[g]])[k > 1]); break
      }
    }
    v <- mixed_get(design, "level", x)
    if (!is.null(v) && (!nzchar(v) || v %in% clusters)) { lev <- v; near <- NULL }
    # Sin pendiente en su propio nivel ni en los inferiores.
    below <- if (nzchar(lev)) c(lev, Filter(function(h) lev %in% up(h), clusters)) else character(0)
    slopes <- setdiff(clusters[varies], below)
    ce <- if (is.numeric(d[[x]])) mixed_get(design, "center", x, default = "none") else "none"
    by <- NULL
    if (ce == "group") {
      by <- Filter(nzchar, unlist(lapply(design, function(r) if (r$k == "center" && r$a == x) r$b)))
      ok <- if (length(slopes)) slopes[order(-n[slopes])] else character(0)
      by <- if (length(by) && by[1] %in% ok) by[1] else utils::head(ok, 1)
      if (!length(by)) { ce <- "none"; by <- NULL }
    }
    list(name = x, numeric = is.numeric(d[[x]]), level = lev, slopes = slopes, near = near, center = ce, by = by,
         # La media de los grupos solo es un predictor si cambia entre ellos.
         can_mean = ce == "group" && stats::sd(tapply(d[[x]], eff[[by]], mean)) > 1e-8 * max(1, stats::sd(d[[x]])),
         means = ce == "group" && isTRUE(mixed_get(design, "means", x)) && stats::sd(tapply(d[[x]], eff[[by]], mean)) > 1e-8 * max(1, stats::sd(d[[x]])))
  })
  list(groups = groups, eff = eff, chain = chain, crossed = crossed, vi = vi, n = nrow(d))
}

# VI de las que un predictor de la agrupación `g` puede explicar la pendiente:
# las que cambian dentro de sus grupos.
mixed_lower <- function(layout, g) names(Filter(function(v) g %in% v$slopes, layout$vi))

# Pendientes posibles en una agrupación: VI e interacciones cuyos componentes
# cambian todos dentro de los grupos.
mixed_slope_terms <- function(layout, g, interactions = character(0)) {
  low <- mixed_lower(layout, g)
  inter <- Filter(function(t) all(strsplit(t, mixed_times, fixed = TRUE)[[1]] %in% low), interactions)
  c(low, inter)
}

mixed_mean_name <- function(x, g, lang = "es") sprintf(if (lang == "es") "%s (media de %s)" else "%s (mean of %s)", x, g)

term_key <- function(p) paste(sort(p), collapse = mixed_times)

# Términos del modelo a partir de la estructura y de lo elegido.
mixed_spec <- function(layout, values, lang = "es") {
  design <- values$design
  vi <- layout$vi
  inter <- lapply(as.character(values$interactions), function(t) strsplit(t, mixed_times, fixed = TRUE)[[1]])
  inter <- Filter(function(p) all(p %in% names(vi)), inter)
  # Interacciones entre niveles (la VI del nivel inferior, primero).
  for (r in design) if (r$k == "mod" && isTRUE(r$v) && r$a %in% names(vi)) {
    g <- vi[[r$a]]$level
    if (nzchar(g) && r$b %in% mixed_lower(layout, g)) inter[[length(inter) + 1]] <- c(r$b, r$a)
  }
  inter <- inter[!duplicated(vapply(inter, term_key, ""))]
  used <- unique(unlist(inter))
  level_rank <- function(x) {
    g <- if (x %in% names(vi)) vi[[x]]$level else sub("^.*\r", "", x)
    if (!nzchar(g)) 0L else { d <- match(g, rev(layout$chain)); if (is.na(d)) 1L else d }
  }
  keep <- Filter(function(x) !nzchar(vi[[x]]$level) || x %in% used || isTRUE(mixed_get(design, "main", x, default = TRUE)), names(vi))
  keep <- keep[order(vapply(keep, level_rank, 0L))]
  means <- Filter(function(x) isTRUE(vi[[x]]$means), keep)
  mean_terms <- lapply(means, function(x) list(x = x, g = vi[[x]]$by, name = mixed_mean_name(x, vi[[x]]$by, lang)))
  # Paso de cada término fijo: 1, observación; 2, niveles superiores; 3, entre niveles.
  stage_of <- function(p) {
    lv <- vapply(p, function(x) vi[[x]]$level, "")
    if (all(!nzchar(lv))) 1L else if (length(unique(lv)) == 1) 2L else 3L
  }
  fixed <- c(lapply(keep, function(x) list(parts = x, stage = stage_of(x), level = vi[[x]]$level)),
             lapply(mean_terms, function(m) list(parts = m$name, stage = 2L, level = m$g)),
             lapply(inter, function(p) list(parts = p, stage = stage_of(p), level = {
               lv <- unique(vapply(p, function(x) vi[[x]]$level, "")); if (length(lv) == 1) lv else NA_character_ })))
  names(fixed) <- vapply(fixed, function(t) paste(t$parts, collapse = mixed_times), "")
  random <- list()
  for (g in c(layout$chain, layout$crossed)) {
    sl <- Filter(function(t) isTRUE(mixed_get(design, "slope", g, t)), mixed_slope_terms(layout, g, as.character(values$interactions)))
    int <- isTRUE(mixed_get(design, "int", g, default = TRUE))
    if (!int && !length(sl)) next
    random[[g]] <- list(group = g, int = int, slopes = lapply(sl, function(t) strsplit(t, mixed_times, fixed = TRUE)[[1]]),
                        cor = isTRUE(mixed_get(design, "cor", g, default = TRUE)))
  }
  list(fixed = fixed, random = random, means = mean_terms)
}

# Datos con las VI centradas y las medias de los grupos.
mixed_predictors <- function(d, layout, spec) {
  out <- list(); notes <- list(grand = character(0), group = character(0))
  for (x in names(layout$vi)) {
    v <- layout$vi[[x]]; z <- d[[x]]
    if (!v$numeric) z <- droplevels(as.factor(z))
    else if (v$center == "grand") { z <- z - mean(z); notes$grand <- c(notes$grand, x) }
    else if (v$center == "group") { z <- z - stats::ave(z, layout$eff[[v$by]]); notes$group <- c(notes$group, sprintf("%s (%s)", x, v$by)) }
    out[[x]] <- z
  }
  # La media de los grupos, centrada en la media general.
  for (m in spec$means) { z <- stats::ave(d[[m$x]], layout$eff[[m$g]]); out[[m$name]] <- z - mean(z) }
  attr(out, "centered") <- notes
  out
}

# Matriz de diseño: una columna por VI continua y k - 1 por factor. `coding`:
# "ref" (categoría de referencia) o "sum" (desviación, para las pruebas globales).
mixed_matrix <- function(z, terms, coding = "ref", reference = "first", xlev = NULL, intercept = TRUE) {
  n <- if (length(z)) length(z[[1]]) else 0L
  base <- list()
  col1 <- function(p) {
    x <- z[[p]]
    if (is.numeric(x)) return(matrix(x, ncol = 1, dimnames = list(NULL, p)))
    lv <- xlev[[p]] %||% levels(x)
    ref <- if (reference == "last") lv[length(lv)] else lv[1]
    oth <- setdiff(lv, ref)
    M <- vapply(oth, function(l) as.numeric(x == l) - if (coding == "sum") as.numeric(x == ref) else 0, numeric(length(x)))
    matrix(M, ncol = length(oth), dimnames = list(NULL, paste0(p, ": ", oth)))
  }
  cols <- list(); assign <- integer(0)
  for (i in seq_along(terms)) {
    M <- NULL
    for (p in terms[[i]]) {
      if (is.null(base[[p]])) base[[p]] <- col1(p)
      B <- base[[p]]
      M <- if (is.null(M)) B else do.call(cbind, lapply(seq_len(ncol(M)), function(a) {
        out <- M[, a] * B
        colnames(out) <- paste(colnames(M)[a], colnames(B), sep = mixed_times)
        out
      }))
    }
    cols[[i]] <- M; assign <- c(assign, rep(i, ncol(M)))
  }
  X <- do.call(cbind, cols)
  if (intercept) {
    n <- if (is.null(X)) n else nrow(X)
    X <- cbind(matrix(1, n, 1, dimnames = list(NULL, "(Intercept)")), X); assign <- c(0L, assign)
  }
  attr(X, "assign") <- assign
  X
}

# Ecuaciones -----------------------------------------------------------------------------

# Ecuación del modelo por niveles (solo con agrupaciones anidadas) y combinada,
# como textos con ~subíndices~. `fam`: resultado de mixed_family().
mixed_equations <- function(layout, spec, fam, dv, lang = "es") {
  T <- function(es, en) if (lang == "es") es else en
  esc <- function(x) gsub("([*~^])", "", x)
  lhs <- fam$lhs(esc(dv))
  prod_of <- function(p) paste(esc(p), collapse = "\u00b7")
  # Combinada
  b <- vapply(seq_along(spec$fixed), function(i) sprintf("\u03b2~%d~\u00b7%s", i, prod_of(spec$fixed[[i]]$parts)), "")
  u <- unlist(lapply(spec$random, function(r) {
    g <- esc(r$group)
    c(if (r$int) sprintf("*u*~0(%s)~", g),
      vapply(seq_along(r$slopes), function(i) sprintf("*u*~%d(%s)~\u00b7%s", i, g, prod_of(r$slopes[[i]])), ""))
  }))
  err <- if (fam$resid) "*e*"
  combined <- paste(lhs, "=", paste(c("\u03b2~0~", b, u, err), collapse = " + "))
  if (length(layout$crossed) || !length(layout$chain)) return(list(levels = NULL, combined = combined))
  # Por niveles: cada coeficiente de un nivel es la variable dependiente del
  # siguiente. Los coeficientes se identifican por la secuencia de VI que los
  # forman, y se numeran en su nivel.
  vi_level <- function(x) { if (x %in% names(layout$vi)) layout$vi[[x]]$level else { m <- Filter(function(k) k$name == x, spec$means); m[[1]]$g } }
  lev <- c("", rev(layout$chain))           # observación, nivel 2, nivel 3...
  rank <- function(x) match(vi_level(x), lev)
  # Cada término fijo se reparte por niveles: parte de cada nivel (producto).
  split_term <- function(p) lapply(seq_along(lev), function(l) p[vapply(p, rank, 0L) == l])
  parts <- lapply(spec$fixed, function(t) split_term(t$parts))
  slopes <- unlist(lapply(spec$random, function(r) lapply(c(if (r$int) list(character(0)), r$slopes), function(p)
    list(l = match(r$group, lev), parts = split_term(p)))), recursive = FALSE)
  key <- function(p) paste(p, collapse = "\u00b7")
  greek <- c("\u03b2", "\u03b3", "\u03b4", "\u03b8", "\u03bb"); res <- c("*e*", "*u*", "*v*", "*w*", "*z*")
  lines <- list()
  todo <- list(list(name = lhs, path = character(0), id = ""))
  for (l in seq_along(lev)) {
    nxt <- list(); txt <- character(0)
    for (cf in todo) {
      # Términos (fijos o aleatorios) que contienen este coeficiente.
      pre <- function(P) vapply(P[seq_len(l - 1)], key, "")
      fits <- function(P) l == 1 || identical(unname(pre(P)), cf$path)
      ks <- unique(c("", unlist(lapply(parts, function(P) if (fits(P)) key(P[[l]]))),
                     unlist(lapply(slopes, function(s) if (s$l > l && fits(s$parts)) key(s$parts[[l]])))))
      rhs <- vapply(seq_along(ks), function(i) {
        id <- paste0(cf$id, i - 1)
        nxt[[length(nxt) + 1]] <<- list(name = sprintf("%s~%s~", greek[l], id), path = c(cf$path, ks[i]), id = id)
        if (nzchar(ks[i])) sprintf("%s~%s~\u00b7%s", greek[l], id, esc(ks[i])) else sprintf("%s~%s~", greek[l], id)
      }, "")
      eps <- if (l == 1) { if (fam$resid) res[1] } else if (any(vapply(slopes, function(s) s$l == l && fits(s$parts), TRUE)))
        sprintf("%s~%s~", res[l], cf$id)
      txt <- c(txt, paste(cf$name, "=", paste(c(rhs, eps), collapse = " + ")))
    }
    lines[[l]] <- list(title = if (l == 1) T("Nivel 1 (observaci\u00f3n)", "Level 1 (observation)") else sprintf(T("Nivel %d (%s)", "Level %d (%s)"), l, lev[l]),
                       text = txt)
    todo <- nxt
  }
  list(levels = lines, combined = combined)
}
