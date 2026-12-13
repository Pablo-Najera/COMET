# Modelos de ecuaciones estructurales: especificación, sintaxis de lavaan,
# efectos indirectos e identificación -------------------------------------
#
# La especificación sale de las opciones del análisis:
# - variables latentes (`factors`: nombre e indicadores) y variables
#   observadas del modelo estructural (`observed`);
# - papel de cada variable: exógena, mediadora o endógena;
# - efectos (`paths`): lista de list(from, to, type, eq), con type "reg"
#   (efecto directo, from -> to) o "cov" (covarianza, residual si alguna es
#   mediadora o endógena) y eq la etiqueta de igualdad ("" si es libre).
# Los nombres se cambian por alias sintácticos (v1, v2... para las variables
# observadas; F1, F2... para las latentes) para escribir la sintaxis de lavaan.

# Valor de los efectos (JSON del navegador o lista) normalizado: solo efectos
# entre variables del modelo y con sentido según los papeles, sin repetidos.
normalize_paths <- function(v, roles = NULL) {
  if (is.character(v)) {
    v <- if (length(v) && nzchar(v[1])) tryCatch(jsonlite::fromJSON(v[1], simplifyVector = FALSE), error = function(e) list())
         else list()
  }
  if (!is.list(v)) return(list())
  out <- list(); seen <- character(0)
  for (p in v) {
    from <- as.character(unlist(p$from)); to <- as.character(unlist(p$to))[1]
    type <- as.character(unlist(p$type))[1]
    if (!length(from) || is.na(to) || !nzchar(to) || any(!nzchar(from))) next
    if (is.na(type) || !type %in% c("reg", "cov")) type <- "reg"
    eq <- as.character(unlist(p$eq))[1]
    if (is.na(eq)) eq <- ""
    eq <- gsub("[^A-Za-z0-9]", "", eq)
    from <- utils::head(from, 2)
    if (type == "cov") from <- from[1]
    if (!is.null(roles)) {
      if (!sem_path_allowed(from, to, type, roles)) next
    }
    key <- if (type == "cov") paste(sort(c(from, to)), collapse = "\r") else paste(c(paste(sort(from), collapse = "\t"), to), collapse = "\r")
    key <- paste(type, key)
    if (key %in% seen) next
    seen <- c(seen, key)
    geq <- isTRUE(as.logical(unlist(p$geq))[1])
    out[[length(out) + 1]] <- list(from = from, to = to, type = type, eq = if (type == "reg") eq else "", geq = type == "reg" && geq)
  }
  out
}

# ¿Tiene sentido el efecto según los papeles? Directo: de una exógena o
# mediadora a una mediadora o endógena, nunca a sí misma. Covarianza: entre
# dos variables distintas del modelo (las de las exógenas ya son libres).
sem_path_allowed <- function(from, to, type, roles) {
  src <- c(roles$exo, roles$med); dst <- c(roles$med, roles$endo)
  all <- c(roles$exo, roles$med, roles$endo)
  if (type == "cov") return(length(from) == 1 && from != to && from %in% all && to %in% all)
  all(from %in% src) && to %in% dst && !to %in% from
}

# Papeles de las variables (cada variable, en un solo papel; el primero gana).
sem_roles <- function(options) {
  exo <- as.character(options$exogenous); med <- setdiff(as.character(options$mediators), exo)
  endo <- setdiff(as.character(options$endogenous), c(exo, med))
  list(exo = exo, med = med, endo = endo)
}

# Variables latentes con nombre e indicadores.
sem_latents <- function(options) {
  f <- Filter(function(x) nzchar(x$name) && length(x$items), options$factors %||% list())
  stats::setNames(lapply(f, function(x) as.character(x$items)), vapply(f, function(x) x$name, ""))
}

# Variables que pueden tener un papel: las latentes y las observadas.
sem_structural_vars <- function(options) {
  unique(c(names(sem_latents(options)), as.character(options$observed)))
}

# Especificación completa del modelo.
sem_spec <- function(options) {
  roles <- sem_roles(options)
  latents <- sem_latents(options)
  in_model <- c(roles$exo, roles$med, roles$endo)
  paths <- normalize_paths(options$paths, roles)
  list(latents = latents, observed = as.character(options$observed), roles = roles, vars = in_model,
       paths = paths, errors = options$error_cors %||% character(0))
}

# Efectos directos sin interacción (los que forman caminos).
sem_reg_paths <- function(spec) Filter(function(p) p$type == "reg" && length(p$from) == 1, spec$paths)

# ¿Forman los efectos directos algún ciclo? Devuelve las variables del primer
# ciclo encontrado (o NULL).
sem_cycle <- function(spec) {
  reg <- Filter(function(p) p$type == "reg", spec$paths)
  if (!length(reg)) return(NULL)
  edges <- do.call(rbind, lapply(reg, function(p) cbind(p$from, p$to)))
  nodes <- unique(c(edges))
  state <- stats::setNames(rep(0L, length(nodes)), nodes)
  stack <- character(0); found <- NULL
  visit <- function(v) {
    if (!is.null(found)) return()
    state[[v]] <<- 1L; stack <<- c(stack, v)
    for (w in edges[edges[, 1] == v, 2]) {
      if (!is.null(found)) return()
      if (state[[w]] == 1L) { found <<- c(stack[match(w, stack):length(stack)], w); return() }
      if (state[[w]] == 0L) visit(w)
    }
    stack <<- stack[-length(stack)]; state[[v]] <<- 2L
  }
  for (v in nodes) if (state[[v]] == 0L) visit(v)
  found
}

# Caminos indirectos: todos los caminos dirigidos de longitud >= 2 entre dos
# variables (también en serie), por medio de los efectos directos sin
# interacción. Devuelve una lista de vectores de variables (del origen al
# destino), como mucho `max` caminos.
sem_indirect_paths <- function(spec, max = 500) {
  reg <- sem_reg_paths(spec)
  if (length(reg) < 2) return(list())
  from <- vapply(reg, function(p) p$from, ""); to <- vapply(reg, `[[`, "", "to")
  out <- list()
  walk <- function(path) {
    if (length(out) >= max) return()
    last <- path[length(path)]
    for (w in to[from == last]) {
      if (w %in% path) next
      np <- c(path, w)
      if (length(np) >= 3) out[[length(out) + 1]] <<- np
      walk(np)
    }
  }
  for (s in unique(from)) walk(s)
  out
}

# Interacciones: un producto por cada pareja de variables (X, W) que aparece
# en algún efecto. Entre observadas, una variable producto (I<k>); con alguna
# latente, una latente producto (FI<k>) con indicadores producto (q<k>_<j>):
# emparejados si las dos tienen el mismo número de indicadores y todos con
# todos si no (una observada cuenta como un indicador).
sem_products <- function(spec) {
  ints <- Filter(function(p) p$type == "reg" && length(p$from) == 2, spec$paths)
  out <- list(); seen <- character(0)
  for (p in ints) {
    key <- paste(sort(p$from), collapse = "\r")
    if (key %in% seen) next
    seen <- c(seen, key)
    k <- length(out) + 1
    comp <- function(v) if (v %in% names(spec$latents)) spec$latents[[v]] else v
    lat <- any(p$from %in% names(spec$latents))
    c1 <- comp(p$from[1]); c2 <- comp(p$from[2])
    pairs <- if (!lat) cbind(c1, c2) else if (length(c1) == length(c2)) cbind(c1, c2) else as.matrix(expand.grid(c1, c2, stringsAsFactors = FALSE))
    out[[k]] <- list(key = key, vars = p$from, latent = lat, pairs = unname(pairs),
                     lat_side = p$from %in% names(spec$latents),
                     alias = if (lat) paste0("FI", k) else paste0("I", k),
                     ind = if (lat) paste0("q", k, "_", seq_len(nrow(pairs))) else character(0))
  }
  out
}
sem_product_of <- function(al, from) {
  key <- paste(sort(from), collapse = "\r")
  for (pr in al$prod) if (pr$key == key) return(pr)
  NULL
}

# Alias sintácticos de las variables del modelo.
sem_aliases <- function(spec) {
  items <- unique(unlist(spec$latents))
  obs <- setdiff(spec$observed[spec$observed %in% spec$vars], items)
  lat <- names(spec$latents)[names(spec$latents) %in% c(spec$vars, sem_latents_needed(spec))]
  ov <- c(unlist(lapply(lat, function(f) spec$latents[[f]])), obs)
  ov <- unique(ov)
  # (paste0 con un vector vacío devuelve "v": sin variables, alias vacíos.)
  alias <- function(prefix, x) if (length(x)) stats::setNames(paste0(prefix, seq_along(x)), x) else stats::setNames(character(0), character(0))
  list(ov = alias("v", ov), lv = alias("F", lat), prod = sem_products(spec))
}

# Las latentes que entran en el modelo: las que tienen papel.
sem_latents_needed <- function(spec) intersect(names(spec$latents), spec$vars)

# Etiqueta del efecto k en el grupo g (de G): p<k> o, si está igualado,
# e_<letra>; con varios grupos, con el sufijo _g<g> salvo que el efecto sea
# igual en todos los grupos.
sem_label <- function(spec, k, g = 1, G = 1) {
  p <- spec$paths[[k]]
  base <- if (nzchar(p$eq %||% "")) paste0("e_", p$eq) else paste0("p", k)
  if (G > 1 && !isTRUE(p$geq)) paste0(base, "_g", g) else base
}
sem_path_labels <- function(spec) vapply(seq_along(spec$paths), function(k) if (spec$paths[[k]]$type == "reg") sem_label(spec, k) else "", "")

# Sintaxis de lavaan del modelo, con alias. Devuelve la sintaxis y los
# parámetros definidos (efectos indirectos, totales y condicionados).
# `mod_sd`: DT de las moderadoras observadas (de los datos; para los efectos
# condicionados en -1 DT, la media y +1 DT); `G`: número de grupos.
sem_syntax <- function(spec, al, latent_scale = "first", exo_cov = TRUE, mod_sd = list(), G = 1) {
  a <- c(al$ov, al$lv)
  for (pr in al$prod) a[[paste0("\u00d7", pr$key)]] <- pr$alias
  term <- function(from) if (length(from) == 2) sem_product_of(al, from)$alias else a[[from]]
  lab_vec <- function(k) {
    l <- vapply(seq_len(G), function(g) sem_label(spec, k, g, G), "")
    if (G > 1) paste0("c(", paste(l, collapse = ", "), ")") else l
  }
  lines <- character(0)
  for (f in names(al$lv)) {
    it <- al$ov[spec$latents[[f]]]
    if (latent_scale == "var") {
      lines <- c(lines, paste0(al$lv[[f]], " =~ NA*", it[1], if (length(it) > 1) paste0(" + ", paste(it[-1], collapse = " + "))),
                 paste0(al$lv[[f]], " ~~ 1*", al$lv[[f]]))
    } else lines <- c(lines, paste0(al$lv[[f]], " =~ ", paste(it, collapse = " + ")))
  }
  # Latentes producto: sus indicadores, con los errores de los que comparten
  # un indicador de una latente correlacionados (Marsh et al., 2004). Una
  # observada no tiene error de medida: compartirla no correlaciona los errores
  # (y correlacionarlos dejaría el modelo sin identificar).
  for (pr in Filter(function(x) x$latent, al$prod)) {
    lines <- c(lines, paste0(pr$alias, " =~ ", paste(pr$ind, collapse = " + ")))
    n <- length(pr$ind)
    if (n > 1) for (i in 1:(n - 1)) for (j in (i + 1):n)
      if ((pr$lat_side[1] && pr$pairs[i, 1] == pr$pairs[j, 1]) || (pr$lat_side[2] && pr$pairs[i, 2] == pr$pairs[j, 2])) lines <- c(lines, paste0(pr$ind[i], " ~~ ", pr$ind[j]))
  }
  reg_k <- which(vapply(spec$paths, function(p) p$type == "reg", TRUE))
  if (length(reg_k)) {
    to <- vapply(spec$paths[reg_k], `[[`, "", "to")
    for (y in unique(to)) {
      ks <- reg_k[to == y]
      terms <- vapply(ks, function(k) paste0(lab_vec(k), "*", term(spec$paths[[k]]$from)), "")
      lines <- c(lines, paste0(a[[y]], " ~ ", paste(terms, collapse = " + ")))
    }
  }
  for (p in Filter(function(p) p$type == "cov", spec$paths)) lines <- c(lines, paste0(a[[p$from]], " ~~ ", a[[p$to]]))
  if (length(spec$errors)) {
    for (e in spec$errors) {
      pr <- strsplit(e, " \u2013 ", fixed = TRUE)[[1]]
      if (length(pr) == 2 && all(pr %in% names(al$ov))) lines <- c(lines, paste0(al$ov[[pr[1]]], " ~~ ", al$ov[[pr[2]]]))
    }
  }
  # Covarianzas entre las exógenas: libres (como lavaan) o fijadas en 0.
  exo <- spec$roles$exo
  if (!exo_cov && length(exo) > 1) {
    cb <- utils::combn(exo, 2)
    lines <- c(lines, paste0(a[cb[1, ]], " ~~ 0*", a[cb[2, ]]))
  }
  defined <- list()
  # Varianza de las moderadoras latentes exógenas (para sus DT).
  ints <- reg_k[vapply(spec$paths[reg_k], function(p) length(p$from) == 2, TRUE)]
  mods <- unique(vapply(spec$paths[ints], function(p) p$from[2], ""))
  lat_mods <- intersect(mods, intersect(names(al$lv), exo))
  for (w in lat_mods) {
    v <- vapply(seq_len(G), function(g) paste0("vw", match(w, names(al$lv)), if (G > 1) paste0("_g", g) else ""), "")
    lines <- c(lines, paste0(al$lv[[w]], " ~~ ", if (G > 1) paste0("c(", paste(v, collapse = ", "), ")") else v, "*", al$lv[[w]]))
  }
  sd_expr <- function(w, g) {
    if (w %in% lat_mods) paste0("sqrt(vw", match(w, names(al$lv)), if (G > 1) paste0("_g", g) else "", ")")
    else if (!is.null(mod_sd[[w]])) format(signif(mod_sd[[w]], 10), scientific = FALSE) else NA_character_
  }
  # Etiqueta del efecto simple x -> y en el grupo g (NA si no existe).
  lab_of <- function(x, y, g) {
    k <- reg_k[vapply(spec$paths[reg_k], function(p) length(p$from) == 1 && p$from == x && p$to == y, TRUE)]
    if (length(k)) sem_label(spec, k[1], g, G) else NA_character_
  }
  # Moderaciones del efecto x -> y: lista de (moderadora, etiqueta del producto).
  mod_of <- function(x, y, g) {
    out <- list()
    for (k in ints) {
      p <- spec$paths[[k]]
      if (p$to == y && x %in% p$from) out[[length(out) + 1]] <- list(w = setdiff(p$from, x)[1], lab = sem_label(spec, k, g, G), k = k)
    }
    out
  }
  sfx <- function(g) if (G > 1) paste0("_g", g) else ""
  levels3 <- c(lo = -1, mid = 0, hi = 1)
  for (g in seq_len(G)) {
    # Efectos condicionados (pendientes simples) de la variable focal.
    for (k in ints) {
      p <- spec$paths[[k]]
      x <- p$from[1]; w <- p$from[2]; y <- p$to
      sdw <- sd_expr(w, g)
      if (is.na(sdw)) next
      b1 <- lab_of(x, y, g); b3 <- sem_label(spec, k, g, G)
      for (lv in names(levels3)) {
        nm <- paste0("cs", k, lv, sfx(g))
        ex <- paste0(if (is.na(b1)) "0" else b1, " + ", b3, "*(", levels3[[lv]], "*", sdw, ")")
        lines <- c(lines, paste0(nm, " := ", ex))
        defined[[length(defined) + 1]] <- list(name = nm, kind = "simple", path = c(x, y), mod = w, level = lv, group = g)
      }
    }
    # Efectos indirectos y totales (y condicionados si algún tramo está moderado).
    ind <- sem_indirect_paths(spec)
    if (!length(ind)) next
    pairs <- unique(vapply(ind, function(pth) paste(pth[1], pth[length(pth)], sep = "\r"), ""))
    n <- 0
    for (prr in pairs) {
      ends <- strsplit(prr, "\r", fixed = TRUE)[[1]]
      these <- Filter(function(pth) pth[1] == ends[1] && pth[length(pth)] == ends[2], ind)
      ind_names <- character(0)
      for (pth in these) {
        n <- n + 1
        nm <- paste0("ind", n, sfx(g))
        links <- vapply(seq_len(length(pth) - 1), function(i) lab_of(pth[i], pth[i + 1], g), "")
        lines <- c(lines, paste0(nm, " := ", paste(links, collapse = "*")))
        defined[[length(defined) + 1]] <- list(name = nm, kind = "indirect", path = pth, group = g)
        ind_names <- c(ind_names, nm)
        # Mediación moderada: tramos moderados por una misma moderadora con DT.
        mm <- lapply(seq_len(length(pth) - 1), function(i) mod_of(pth[i], pth[i + 1], g))
        ws <- unique(unlist(lapply(mm, function(z) vapply(z, `[[`, "", "w"))))
        if (length(ws) == 1 && !is.na(sd_expr(ws, g))) {
          sdw <- sd_expr(ws, g)
          for (lv in names(levels3)) {
            fac <- vapply(seq_along(links), function(i) {
              if (!length(mm[[i]])) return(links[i])
              paste0("(", links[i], " + ", mm[[i]][[1]]$lab, "*(", levels3[[lv]], "*", sdw, "))")
            }, "")
            cn <- paste0("ci", n, lv, sfx(g))
            lines <- c(lines, paste0(cn, " := ", paste(fac, collapse = "*")))
            defined[[length(defined) + 1]] <- list(name = cn, kind = "cond_indirect", path = pth, mod = ws, level = lv, group = g)
          }
          moderated <- which(lengths(mm) > 0)
          if (length(moderated) == 1) {
            i <- moderated
            idx <- paste(c(mm[[i]][[1]]$lab, links[-i]), collapse = "*")
            cn <- paste0("imm", n, sfx(g))
            lines <- c(lines, paste0(cn, " := ", idx))
            defined[[length(defined) + 1]] <- list(name = cn, kind = "index_mm", path = pth, mod = ws, group = g)
          }
        }
      }
      direct <- lab_of(ends[1], ends[2], g)
      if (length(ind_names) > 1) {
        n <- n + 1; nm <- paste0("tind", n, sfx(g))
        lines <- c(lines, paste0(nm, " := ", paste(ind_names, collapse = " + ")))
        defined[[length(defined) + 1]] <- list(name = nm, kind = "total_indirect", path = ends, group = g)
      }
      n <- n + 1; nm <- paste0("tot", n, sfx(g))
      lines <- c(lines, paste0(nm, " := ", paste(c(if (!is.na(direct)) direct, ind_names), collapse = " + ")))
      defined[[length(defined) + 1]] <- list(name = nm, kind = "total", path = ends, group = g)
    }
  }
  # Multigrupo: diferencia de cada efecto indirecto con el del primer grupo.
  if (G > 1) {
    first <- Filter(function(d) d$kind == "indirect" && d$group == 1, defined)
    for (d in first) {
      base <- sub("_g1$", "", d$name)
      for (g in 2:G) {
        nm <- paste0("d", base, "_g", g)
        lines <- c(lines, paste0(nm, " := ", base, "_g", g, " - ", base, "_g1"))
        defined[[length(defined) + 1]] <- list(name = nm, kind = "diff_indirect", path = d$path, group = g)
      }
    }
  }
  list(syntax = paste(lines, collapse = "\n"), defined = defined, labels = sem_path_labels(spec))
}

# Identificación ------------------------------------------------------------
#
# Sin datos: el modelo está (localmente) identificado si la matriz de
# derivadas de las varianzas y covarianzas implicadas respecto de los
# parámetros libres tiene rango completo. Se evalúa numéricamente en dos
# puntos aleatorios de los parámetros. Los parámetros no identificados son los
# que intervienen en el espacio nulo de esa matriz.
sem_identification <- function(syntax, latent_scale = "first", seed = 1) {
  pt <- tryCatch(lavaan::lavaanify(syntax, model.type = "sem", auto = TRUE, fixed.x = FALSE, meanstructure = FALSE,
                                   int.ov.free = FALSE, int.lv.free = FALSE, std.lv = FALSE, auto.cov.y = FALSE,
                                   auto.fix.first = latent_scale != "var", auto.th = FALSE, auto.delta = FALSE),
                 error = function(e) NULL)
  if (is.null(pt)) return(NULL)
  pt <- pt[pt$op %in% c("=~", "~", "~~"), , drop = FALSE]
  lv <- unique(pt$lhs[pt$op == "=~"])
  allv <- unique(c(pt$lhs, pt$rhs))
  ov <- setdiff(allv, lv)
  vars <- c(ov, lv); n <- length(vars)
  idx <- function(x) match(x, vars)
  free <- pt$free > 0
  # Parámetros con la misma etiqueta (igualdades): uno solo.
  key <- ifelse(free & nzchar(pt$label), paste0("L:", pt$label), paste0("R:", seq_len(nrow(pt))))
  keys <- unique(key[free])
  q <- length(keys)
  pstar <- length(ov) * (length(ov) + 1) / 2
  if (!q) return(list(identified = TRUE, df = pstar, q = 0, pstar = pstar, bad = pt[0, c("lhs", "op", "rhs")]))
  implied <- function(theta, base) {
    vals <- base
    vals[free] <- theta[match(key[free], keys)]
    A <- matrix(0, n, n); S <- matrix(0, n, n)
    for (r in seq_len(nrow(pt))) {
      v <- vals[r]; l <- idx(pt$lhs[r]); h <- idx(pt$rhs[r])
      switch(pt$op[r],
        "=~" = A[h, l] <- v,
        "~" = A[l, h] <- v,
        "~~" = { S[l, h] <- v; S[h, l] <- v })
    }
    B <- solve(diag(n) - A)
    Sig <- B %*% S %*% t(B)
    so <- Sig[seq_along(ov), seq_along(ov), drop = FALSE]
    so[lower.tri(so, diag = TRUE)]
  }
  set.seed(seed)
  start_values <- function() {
    base <- ifelse(is.na(pt$ustart), 0, pt$ustart)
    th <- numeric(q)
    for (j in seq_len(q)) {
      r <- which(key == keys[j])[1]
      th[j] <- switch(pt$op[r],
        "=~" = stats::runif(1, .5, .9),
        "~" = stats::runif(1, .15, .45) * sample(c(-1, 1), 1),
        "~~" = if (pt$lhs[r] == pt$rhs[r]) stats::runif(1, .5, 1.2) else stats::runif(1, .05, .2) * sample(c(-1, 1), 1))
    }
    list(base = base, theta = th)
  }
  jac <- function(sv) {
    h <- 1e-5
    f0 <- implied(sv$theta, sv$base)
    J <- matrix(0, length(f0), q)
    for (j in seq_len(q)) {
      tp <- sv$theta; tm <- sv$theta
      tp[j] <- tp[j] + h; tm[j] <- tm[j] - h
      J[, j] <- (implied(tp, sv$base) - implied(tm, sv$base)) / (2 * h)
    }
    J
  }
  best <- NULL
  for (k in 1:2) {
    J <- tryCatch(jac(start_values()), error = function(e) NULL)
    if (is.null(J)) next
    sv <- svd(J, nv = ncol(J))
    tol <- max(dim(J)) * sv$d[1] * 1e-7
    rk <- sum(sv$d > tol)
    if (is.null(best) || rk > best$rank) best <- list(rank = rk, svd = sv)
  }
  if (is.null(best)) return(NULL)
  deficient <- q - best$rank
  bad <- pt[0, c("lhs", "op", "rhs")]
  if (deficient > 0) {
    V <- best$svd$v[, (q - deficient + 1):q, drop = FALSE]
    inv <- sqrt(rowSums(V^2)) > .05
    rows <- which(free & key %in% keys[inv])
    bad <- pt[rows, c("lhs", "op", "rhs")]
  }
  list(identified = deficient == 0, deficient = deficient, df = pstar - q, q = q, pstar = pstar, bad = bad)
}

# Clave de la especificación que se estima: cambia con cualquier opción que
# cambie el modelo o su estimación (no con las de la salida).
sem_spec_ids <- function() c("items", "observed", "factors", "error_cors", "latent_scale", "exogenous", "mediators",
                             "endogenous", "paths", "exo_cov", "estimator", "missing", "boot", "n_boot", "boot_type",
                             "seed", "ci_level", "center", "group", "inv_level", "inv_free", "syntax")
sem_key <- function(options) {
  x <- options[intersect(sem_spec_ids(), names(options))]
  substr(rlang::hash(x), 1, 16)
}
