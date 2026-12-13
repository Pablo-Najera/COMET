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
    key <- if (type == "cov") paste(sort(c(from, to)), collapse = "\r") else paste(c(paste(from, collapse = "\t"), to), collapse = "\r")
    key <- paste(type, key)
    if (key %in% seen) next
    seen <- c(seen, key)
    out[[length(out) + 1]] <- list(from = from, to = to, type = type, eq = if (type == "reg") eq else "")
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

# Alias sintácticos de las variables del modelo.
sem_aliases <- function(spec) {
  items <- unique(unlist(spec$latents))
  obs <- setdiff(spec$observed[spec$observed %in% spec$vars], items)
  lat <- names(spec$latents)[names(spec$latents) %in% c(spec$vars, sem_latents_needed(spec))]
  ov <- c(unlist(lapply(lat, function(f) spec$latents[[f]])), obs)
  ov <- unique(ov)
  # (paste0 con un vector vacío devuelve "v": sin variables, alias vacíos.)
  alias <- function(prefix, x) if (length(x)) stats::setNames(paste0(prefix, seq_along(x)), x) else stats::setNames(character(0), character(0))
  list(ov = alias("v", ov), lv = alias("F", lat))
}

# Las latentes que entran en el modelo: las que tienen papel.
sem_latents_needed <- function(spec) intersect(names(spec$latents), spec$vars)

# Etiquetas de los parámetros de los efectos directos: p1, p2... o la
# etiqueta de igualdad (e_<letra>) compartida.
sem_path_labels <- function(spec) {
  vapply(seq_along(spec$paths), function(k) {
    p <- spec$paths[[k]]
    if (p$type != "reg") return("")
    if (nzchar(p$eq)) paste0("e_", p$eq) else paste0("p", k)
  }, "")
}

# Sintaxis de lavaan del modelo, con alias. Devuelve la sintaxis y los
# parámetros definidos (efectos indirectos y totales).
sem_syntax <- function(spec, al, latent_scale = "first", exo_cov = TRUE) {
  a <- c(al$ov, al$lv)
  lines <- character(0)
  for (f in names(al$lv)) {
    it <- al$ov[spec$latents[[f]]]
    if (latent_scale == "var") {
      lines <- c(lines, paste0(al$lv[[f]], " =~ NA*", it[1], if (length(it) > 1) paste0(" + ", paste(it[-1], collapse = " + "))),
                 paste0(al$lv[[f]], " ~~ 1*", al$lv[[f]]))
    } else lines <- c(lines, paste0(al$lv[[f]], " =~ ", paste(it, collapse = " + ")))
  }
  labs <- sem_path_labels(spec)
  reg_k <- which(vapply(spec$paths, function(p) p$type == "reg", TRUE))
  if (length(reg_k)) {
    to <- vapply(spec$paths[reg_k], `[[`, "", "to")
    for (y in unique(to)) {
      ks <- reg_k[to == y]
      terms <- vapply(ks, function(k) paste0(labs[k], "*", paste(a[spec$paths[[k]]$from], collapse = ":")), "")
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
  # Efectos indirectos y totales.
  ind <- sem_indirect_paths(spec)
  defined <- list()
  if (length(ind)) {
    reg <- spec$paths[reg_k]
    lab_of <- function(x, y) {
      k <- reg_k[vapply(reg, function(p) length(p$from) == 1 && p$from == x && p$to == y, TRUE)]
      labs[k[1]]
    }
    pairs <- unique(vapply(ind, function(pth) paste(pth[1], pth[length(pth)], sep = "\r"), ""))
    n <- 0
    for (pr in pairs) {
      ends <- strsplit(pr, "\r", fixed = TRUE)[[1]]
      these <- Filter(function(pth) pth[1] == ends[1] && pth[length(pth)] == ends[2], ind)
      ind_names <- character(0)
      for (pth in these) {
        n <- n + 1
        nm <- paste0("ind", n)
        prod <- paste(vapply(seq_len(length(pth) - 1), function(i) lab_of(pth[i], pth[i + 1]), ""), collapse = "*")
        lines <- c(lines, paste0(nm, " := ", prod))
        defined[[length(defined) + 1]] <- list(name = nm, kind = "indirect", path = pth)
        ind_names <- c(ind_names, nm)
      }
      direct <- lab_of(ends[1], ends[2])
      if (length(ind_names) > 1) {
        n <- n + 1; nm <- paste0("tind", n)
        lines <- c(lines, paste0(nm, " := ", paste(ind_names, collapse = " + ")))
        defined[[length(defined) + 1]] <- list(name = nm, kind = "total_indirect", path = ends)
      }
      n <- n + 1; nm <- paste0("tot", n)
      lines <- c(lines, paste0(nm, " := ", paste(c(if (!is.na(direct)) direct, ind_names), collapse = " + ")))
      defined[[length(defined) + 1]] <- list(name = nm, kind = "total", path = ends)
    }
  }
  list(syntax = paste(lines, collapse = "\n"), defined = defined, labels = labs)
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
                             "seed", "ci_level")
sem_key <- function(options) {
  x <- options[intersect(sem_spec_ids(), names(options))]
  substr(rlang::hash(x), 1, 16)
}
