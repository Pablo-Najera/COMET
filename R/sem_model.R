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
    if (is.na(type) || !type %in% c("reg", "cov", "nocov")) type <- "reg"
    eq <- as.character(unlist(p$eq))[1]
    if (is.na(eq)) eq <- ""
    eq <- gsub("[^A-Za-z0-9]", "", eq)
    from <- utils::head(from, 2)
    if (type != "reg") from <- from[1]
    if (!is.null(roles)) {
      if (!sem_path_allowed(from, to, type, roles)) next
    }
    key <- if (type != "reg") paste(sort(c(from, to)), collapse = "\r") else paste(c(paste(sort(from), collapse = "\t"), to), collapse = "\r")
    # Una pareja es covarianza («cov») o covarianza quitada («nocov»), no las dos.
    key <- paste(if (type == "reg") "reg" else "pair", key)
    if (key %in% seen) next
    seen <- c(seen, key)
    geq <- isTRUE(as.logical(unlist(p$geq))[1])
    out[[length(out) + 1]] <- list(from = from, to = to, type = type, eq = if (type == "nocov") "" else eq, geq = type == "reg" && geq)
  }
  out
}

# ¿Tiene sentido el efecto según los papeles? Directo: entre dos variables
# del modelo cualesquiera (el papel se ajusta solo), nunca a sí misma; las
# variables nominales que lo reciban se avisan al dibujarlo y al estimar. Covarianza: entre
# dos exógenas (las hay por defecto; «nocov» quita una) o entre los residuos
# de dos mediadoras o endógenas; nunca entre una exógena y el residuo de una
# endógena (Pablo, 17-12).
sem_path_allowed <- function(from, to, type, roles) {
  all_vars <- c(roles$exo, roles$med, roles$endo); dst <- c(roles$med, roles$endo)
  if (type %in% c("cov", "nocov")) {
    if (length(from) != 1 || from == to) return(FALSE)
    both_exo <- from %in% roles$exo && to %in% roles$exo
    if (type == "nocov") return(both_exo)
    return(both_exo || (from %in% dst && to %in% dst))
  }
  all(from %in% all_vars) && to %in% all_vars && !to %in% from
}

# Papeles de las variables (Pablo, 19-12). Las cajas dan solo el papel de
# partida (exógenas o endógenas); el papel efectivo sale de los efectos:
# - una exógena que recibe algún efecto pasa a ser endógena;
# - una endógena que además produce efectos se muestra como mediadora (`med`).
# Las endógenas de la caja siguen siéndolo aunque aún no reciban efectos.
# `mediators` es de proyectos anteriores a la 0.1.10: cuenta como endógena.
sem_roles <- function(options, paths = options$paths) {
  exo0 <- unique(as.character(options$exogenous))
  endo0 <- setdiff(unique(c(as.character(options$mediators), as.character(options$endogenous))), exo0)
  vars <- c(exo0, endo0)
  reg <- Filter(function(p) p$type == "reg" && all(p$from %in% vars) && p$to %in% vars && !p$to %in% p$from,
                normalize_paths(paths))
  recv <- unique(vapply(reg, function(p) p$to, ""))
  send <- unique(unlist(lapply(reg, function(p) p$from)))
  exo <- setdiff(exo0, recv)
  en <- setdiff(vars, exo)
  list(exo = exo, med = en[en %in% send], endo = en[!en %in% send])
}

# Variables que han cambiado de papel (exógena <-> endógena) entre dos
# versiones de las opciones, para avisar de ello.
sem_role_changes <- function(old, new) {
  ro <- sem_roles(old); rn <- sem_roles(new)
  list(to_endo = intersect(ro$exo, c(rn$med, rn$endo)), to_exo = intersect(c(ro$med, ro$endo), rn$exo))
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
  eqs <- sem_eqs(options$equalities)
  # Las letras de los efectos están en las igualdades; la de cada efecto (si
  # no está allí, la antigua del propio efecto).
  for (k in seq_along(paths)) if (paths[[k]]$type %in% c("reg", "cov")) {
    e <- eqs[[sem_param_key(paths[[k]])]]
    if (!is.null(e)) paths[[k]]$eq <- e else if (length(eqs)) paths[[k]]$eq <- ""
  }
  nocov <- lapply(Filter(function(p) p$type == "nocov", paths), function(p) sort(c(p$from, p$to)))
  paths <- Filter(function(p) p$type != "nocov", paths)
  list(latents = latents, observed = as.character(options$observed), roles = roles, vars = in_model,
       paths = paths, errors = options$error_cors %||% character(0), nocov = nocov, eqs = eqs)
}

# Parámetros e igualdades -------------------------------------------------
#
# Cada parámetro que se puede igualar tiene una clave:
#   reg:X>Y (efecto; X×W>Y en las interacciones), load:F>i (carga),
#   cov:A|B (covarianza entre variables del modelo estructural, ordenadas),
#   err:i|j (correlación entre errores de dos indicadores), var:X (varianza o
#   varianza residual), int:X (intersección o media), thr:i|k (umbral k).
# Las igualdades (`equalities`) son una lista de list(key, eq): los
# parámetros con la misma letra se estiman iguales (sin estandarizar). Solo se
# igualan parámetros del mismo tipo: si una letra aparece en tipos distintos,
# vale para el primero.
sem_param_key <- function(p) {
  if (p$type == "reg") paste0("reg:", paste(p$from, collapse = "\u00d7"), ">", p$to)
  else paste0("cov:", paste(sort(c(p$from, p$to)), collapse = "|"))
}
sem_param_type <- function(key) sub(":.*$", "", key)

sem_eqs <- function(v) {
  if (is.character(v)) v <- if (length(v) && nzchar(v[1])) tryCatch(jsonlite::fromJSON(v[1], simplifyVector = FALSE), error = function(e) list()) else list()
  if (!is.list(v)) return(list())
  out <- list(); type_of <- list()
  for (x in v) {
    key <- as.character(unlist(x$key))[1]; eq <- gsub("[^A-Za-z0-9]", "", as.character(unlist(x$eq))[1] %||% "")
    if (is.na(key) || !nzchar(key) || is.na(eq) || !nzchar(eq)) next
    ty <- sem_param_type(key)
    if (!is.null(type_of[[eq]]) && type_of[[eq]] != ty) next
    type_of[[eq]] <- ty
    out[[key]] <- eq
  }
  out
}

# Parámetros que se pueden igualar con los datos y opciones actuales, para la
# lista de Igualar: clave, tipo y texto.
sem_param_list <- function(options, data = NULL) {
  spec <- sem_spec(options)
  out <- list()
  add <- function(key, label) out[[length(out) + 1]] <<- list(key = key, type = sem_param_type(key), label = label)
  for (p in Filter(function(p) p$type == "reg", spec$paths))
    add(sem_param_key(p), paste0(paste(p$from, collapse = " \u00d7 "), " \u2192 ", p$to))
  lat <- intersect(names(spec$latents), c(spec$vars, sem_latents_needed(spec)))
  for (f in lat) for (i in spec$latents[[f]]) add(paste0("load:", f, ">", i), paste0(f, " \u2192 ", i))
  exo <- spec$roles$exo
  if (length(exo) > 1) {
    cb <- utils::combn(exo, 2)
    off <- vapply(spec$nocov, paste, "", collapse = "|")
    for (j in seq_len(ncol(cb))) {
      pr <- sort(cb[, j])
      if (!paste(pr, collapse = "|") %in% off) add(paste0("cov:", paste(pr, collapse = "|")), paste0(pr[1], " \u2194 ", pr[2]))
    }
  }
  for (p in Filter(function(p) p$type == "cov" && !(p$from %in% exo && p$to %in% exo), spec$paths)) {
    pr <- sort(c(p$from, p$to)); add(paste0("cov:", paste(pr, collapse = "|")), paste0(pr[1], " \u2194 ", pr[2]))
  }
  for (e in spec$errors) {
    pr <- strsplit(e, " \u2013 ", fixed = TRUE)[[1]]
    if (length(pr) == 2) { pr <- sort(pr); add(paste0("err:", paste(pr, collapse = "|")), paste0(pr[1], " \u2194 ", pr[2])) }
  }
  items <- unique(unlist(spec$latents[lat]))
  obs <- setdiff(intersect(spec$observed, spec$vars), items)
  for (v in c(spec$vars, items)) add(paste0("var:", v), v)
  if (length(options$group)) for (v in c(intersect(spec$vars, lat), items, obs)) add(paste0("int:", v), v)
  if (!is.null(data)) for (i in items) if (is.factor(data[[i]])) {
    nl <- length(levels(droplevels(data[[i]][!is.na(data[[i]])])))
    for (k in seq_len(max(0, nl - 1))) add(paste0("thr:", i, "|", k), paste0(i, " | t", k))
  }
  keys <- vapply(out, `[[`, "", "key")
  out[!duplicated(keys)]
}

# Variables categóricas del modelo estructural ------------------------------
#
# Las nominales (y las ordinales, si se pide tratarlas como categóricas) entran
# como variables ficticias: una por categoría salvo la de referencia, con el
# nombre «variable = categoría». Solo pueden ser exógenas (predictoras o
# moderadoras). Devuelve, por variable, sus categorías, la de referencia y los
# nombres de sus ficticias.
sem_categorical <- function(options, data) {
  obs <- intersect(as.character(options$observed), names(data))
  out <- list()
  for (v in obs) {
    x <- data[[v]]
    if (!is.factor(x)) next
    if (is.ordered(x) && !isTRUE(options$ord_categorical)) next
    lv <- levels(droplevels(x[!is.na(x)]))
    if (length(lv) < 2) next
    ref <- if (identical(options$reference, "last")) lv[length(lv)] else lv[1]
    others <- setdiff(lv, ref)
    out[[v]] <- list(levels = c(ref, others), ref = ref, others = others, dummies = paste0(v, " = ", others))
  }
  out
}

# Especificación con las categóricas cambiadas por sus ficticias: cada efecto
# o covarianza de una categórica se repite con cada ficticia (y cada
# interacción, con cada ficticia de la moderadora). Cada efecto nuevo guarda de
# dónde viene: `cat_var`/`cat_m` (la categórica que modera, si la hay, y su
# ficticia) y `orig` (el efecto original). Las igualdades se mantienen por
# ficticia (la letra lleva detrás, en mayúsculas, el número de la ficticia).
sem_expand_categorical <- function(spec, cats) {
  if (!length(cats)) return(spec)
  dum <- function(v) if (v %in% names(cats)) cats[[v]]$dummies else v
  swap <- function(x) unlist(lapply(x, dum), use.names = FALSE)
  out <- spec
  out$observed <- swap(spec$observed)
  out$roles <- lapply(spec$roles, swap)
  out$vars <- swap(spec$vars)
  paths <- list()
  for (k in seq_along(spec$paths)) {
    p <- spec$paths[[k]]
    if (!any(c(p$from, p$to) %in% names(cats))) { p$orig <- k; paths[[length(paths) + 1]] <- p; next }
    if (p$type == "cov") {
      for (a in dum(p$from)) for (b in dum(p$to)) paths[[length(paths) + 1]] <- c(p[c("type", "eq", "geq")], list(from = a, to = b, orig = k))
      next
    }
    f1 <- dum(p$from[1]); f2 <- if (length(p$from) == 2) dum(p$from[2]) else NA_character_
    for (i in seq_along(f1)) for (j in seq_along(f2)) {
      q <- p; q$orig <- k
      q$from <- if (is.na(f2[j])) f1[i] else c(f1[i], f2[j])
      ms <- c(if (p$from[1] %in% names(cats)) i, if (length(p$from) == 2 && p$from[2] %in% names(cats)) j)
      if (nzchar(p$eq %||% "") && length(ms)) q$eq <- paste0(p$eq, "D", paste(ms, collapse = "X"))
      # Moderadora categórica (la segunda variable de la interacción).
      if (length(p$from) == 2 && p$from[2] %in% names(cats)) { q$cat_var <- p$from[2]; q$cat_m <- j }
      paths[[length(paths) + 1]] <- q
    }
  }
  out$paths <- paths
  out$orig_paths <- spec$paths
  out$cat <- cats
  out$dummy_of <- unlist(lapply(names(cats), function(v) stats::setNames(rep(v, length(cats[[v]]$dummies)), cats[[v]]$dummies)))
  out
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
# condicionados en -1 DT, la media y +1 DT); `G`: número de grupos;
# `lv_free`: latentes con cargas iguales entre grupos, cuya varianza, con la
# escala en la varianza, se fija en 1 solo en el primer grupo (en los demás se
# estima: fijarla en todos supondría además varianzas latentes iguales).
sem_syntax <- function(spec, al, latent_scale = "first", exo_cov = TRUE, mod_sd = list(), G = 1, cat_mean = list(), lv_free = character(0)) {
  a <- c(al$ov, al$lv)
  for (pr in al$prod) a[[paste0("\u00d7", pr$key)]] <- pr$alias
  term <- function(from) if (length(from) == 2) sem_product_of(al, from)$alias else a[[from]]
  lab_vec <- function(k) {
    l <- vapply(seq_len(G), function(g) sem_label(spec, k, g, G), "")
    if (G > 1) paste0("c(", paste(l, collapse = ", "), ")") else l
  }
  lines <- character(0)
  eqs <- spec$eqs %||% list()
  # Etiqueta de un parámetro igualado (con «*»), o "" si es libre. Con varios
  # grupos, las letras igualan dentro de cada grupo (Pablo, 17-12).
  plab <- function(key) {
    e <- eqs[[key]]
    if (is.null(e)) return("")
    l <- paste0("q_", e, if (G > 1) paste0("_g", seq_len(G)) else "")
    paste0(if (G > 1) paste0("c(", paste(l, collapse = ", "), ")") else l, "*")
  }
  # Moderadoras latentes exógenas: su varianza lleva etiqueta (para sus DT).
  is_int <- vapply(spec$paths, function(p) p$type == "reg" && length(p$from) == 2, TRUE)
  lat_mods <- intersect(unique(vapply(spec$paths[is_int], function(p) p$from[2], "")), intersect(names(al$lv), spec$roles$exo))
  # Con la varianza fijada en 1 no hay nada que etiquetar (su DT es 1).
  var_free <- function(w, g) latent_scale != "var" || (g > 1 && w %in% lv_free)
  var_lab <- function(w) {
    v <- vapply(seq_len(G), function(g) paste0("vw", match(w, names(al$lv)), if (G > 1) paste0("_g", g) else ""), "")
    paste0(if (G > 1) paste0("c(", paste(v, collapse = ", "), ")") else v, "*", al$lv[[w]])
  }
  for (f in names(al$lv)) {
    nm <- spec$latents[[f]]
    it <- al$ov[nm]
    ll <- vapply(nm, function(i) plab(paste0("load:", f, ">", i)), "")
    if (latent_scale == "var") {
      # La primera carga, libre (NA) aunque lleve letra: si no, lavaan la fijaría en 1.
      first <- paste0("NA*", it[1], if (nzchar(ll[1])) paste0(" + ", ll[1], it[1]))
      one <- if (G > 1 && f %in% lv_free) paste0("c(", paste(c("1", rep("NA", G - 1)), collapse = ", "), ")") else "1"
      lines <- c(lines, paste0(al$lv[[f]], " =~ ", first, if (length(it) > 1) paste0(" + ", paste(paste0(ll[-1], it[-1]), collapse = " + "))),
                 paste0(al$lv[[f]], " ~~ ", one, "*", al$lv[[f]], if (f %in% lat_mods && G > 1 && f %in% lv_free) paste0(" + ", var_lab(f))))
    } else lines <- c(lines, paste0(al$lv[[f]], " =~ ", paste(paste0(ll, it), collapse = " + ")))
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
  # Entre latentes producto distintas: los indicadores que comparten un
  # indicador de una latente (x1·B y x1·C) comparten su error.
  lp <- Filter(function(x) x$latent, al$prod)
  if (length(lp) > 1) for (a1 in 1:(length(lp) - 1)) for (a2 in (a1 + 1):length(lp)) {
    p1 <- lp[[a1]]; p2 <- lp[[a2]]
    for (i in seq_along(p1$ind)) for (j in seq_along(p2$ind)) {
      c1 <- p1$pairs[i, p1$lat_side]; c2 <- p2$pairs[j, p2$lat_side]
      if (length(intersect(c1, c2))) lines <- c(lines, paste0(p1$ind[i], " ~~ ", p2$ind[j]))
    }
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
  exo <- spec$roles$exo
  for (p in Filter(function(p) p$type == "cov" && !(p$from %in% exo && p$to %in% exo), spec$paths))
    lines <- c(lines, paste0(a[[p$from]], " ~~ ", plab(sem_param_key(p)), a[[p$to]]))
  if (length(spec$errors)) {
    for (e in spec$errors) {
      pr <- strsplit(e, " \u2013 ", fixed = TRUE)[[1]]
      if (length(pr) == 2 && all(pr %in% names(al$ov)))
        lines <- c(lines, paste0(al$ov[[pr[1]]], " ~~ ", plab(paste0("err:", paste(sort(pr), collapse = "|"))), al$ov[[pr[2]]]))
    }
  }
  # Covarianzas entre las exógenas: libres por defecto (como lavaan); se
  # quitan una a una («nocov», fijadas en 0) o todas (exo_cov = FALSE, de
  # versiones anteriores) y se pueden igualar. Si se toca alguna entre
  # observadas, se estiman todas (fixed.x = FALSE; `free_x`).
  free_x <- !exo_cov
  # Latentes producto con alguna observada exógena: todo libre (abajo).
  lprod <- Filter(function(x) x$latent, al$prod)
  if (length(lprod) && length(setdiff(exo, names(al$lv)))) free_x <- TRUE
  if (length(exo) > 1) {
    cb <- utils::combn(exo, 2)
    # Las ficticias de una misma categórica siempre covarían (son excluyentes).
    same <- if (length(spec$dummy_of)) !is.na(spec$dummy_of[cb[1, ]]) & spec$dummy_of[cb[1, ]] %in% spec$dummy_of[cb[2, ]] &
      spec$dummy_of[cb[1, ]] == spec$dummy_of[cb[2, ]] else rep(FALSE, ncol(cb))
    same[is.na(same)] <- FALSE
    orig <- function(v) if (length(spec$dummy_of) && !is.na(spec$dummy_of[v])) unname(spec$dummy_of[v]) else v
    off_keys <- vapply(spec$nocov %||% list(), paste, "", collapse = "|")
    kind <- vapply(seq_len(ncol(cb)), function(j) {
      if (same[j]) return("free")
      key <- paste(sort(c(orig(cb[1, j]), orig(cb[2, j]))), collapse = "|")
      if (!exo_cov || key %in% off_keys) "zero" else if (!is.null(eqs[[paste0("cov:", key)]])) "label" else "free"
    }, "")
    obs_pair <- !(cb[1, ] %in% names(al$lv)) | !(cb[2, ] %in% names(al$lv))
    if (any(kind != "free" & obs_pair)) free_x <- TRUE
    # Se estima lo que se dibuja (0.1.10): con fixed.x, lavaan no estima la
    # covarianza entre una latente y una observada exógenas (queda en 0), ni
    # incluye una observada exógena que no predice nada. En esos casos, todas
    # libres (fixed.x = FALSE: mismos efectos y ajuste).
    lat_pair <- cb[1, ] %in% names(al$lv) & cb[2, ] %in% names(al$lv)
    preds <- unique(unlist(lapply(Filter(function(p) p$type == "reg", spec$paths), function(p) p$from)))
    obs_exo <- setdiff(exo, names(al$lv))
    if (any(kind == "free" & obs_pair & !lat_pair & (cb[1, ] %in% names(al$lv) | cb[2, ] %in% names(al$lv))) ||
        any(!obs_exo %in% preds & !obs_exo %in% names(spec$dummy_of %||% list()))) free_x <- TRUE
    for (j in seq_len(ncol(cb))) {
      key <- paste0("cov:", paste(sort(c(orig(cb[1, j]), orig(cb[2, j]))), collapse = "|"))
      if (kind[j] == "zero") lines <- c(lines, paste0(a[[cb[1, j]]], " ~~ 0*", a[[cb[2, j]]]))
      else if (kind[j] == "label") lines <- c(lines, paste0(a[[cb[1, j]]], " ~~ ", plab(key), a[[cb[2, j]]]))
      # Entre latentes, siempre explícita (se estima con auto.cov.lv.x = FALSE).
      else if (lat_pair[j] || (free_x && obs_pair[j])) lines <- c(lines, paste0(a[[cb[1, j]]], " ~~ ", a[[cb[2, j]]]))
    }
  }
  # Términos producto (interacciones): covarían libremente con las exógenas y
  # entre sí, como hacía lavaan por defecto con las latentes (auto.cov.lv.x) y
  # con las observadas (fixed.x). Explícitos si hay alguna latente producto o
  # si se estiman todas (free_x).
  if (length(al$prod) && (length(lprod) || free_x)) {
    pa <- vapply(al$prod, function(x) x$alias, ""); pl <- vapply(al$prod, function(x) isTRUE(x$latent), TRUE)
    ex_a <- unname(unlist(a[exo])); ex_l <- exo %in% names(al$lv)
    for (i in seq_along(pa)) {
      for (k in seq_along(ex_a)) if ((pl[i] && ex_l[k]) || free_x) lines <- c(lines, paste0(pa[i], " ~~ ", ex_a[k]))
      for (k in seq_along(pa)) if (k > i && ((pl[i] && pl[k]) || free_x)) lines <- c(lines, paste0(pa[i], " ~~ ", pa[k]))
    }
  }
  # Varianzas, intersecciones y umbrales igualados.
  for (key in names(eqs)) {
    ty <- sem_param_type(key); v <- sub("^[a-z]+:", "", key)
    if (ty == "var") {
      if (!v %in% names(a)) next
      if (latent_scale == "var" && v %in% names(al$lv)) next
      if (v %in% exo && !(v %in% names(al$lv))) free_x <- TRUE
      lines <- c(lines, paste0(a[[v]], " ~~ ", plab(key), a[[v]]))
    } else if (ty == "int") {
      if (v %in% names(a)) lines <- c(lines, paste0(a[[v]], " ~ ", plab(key), "1"))
    } else if (ty == "thr") {
      pr <- strsplit(v, "|", fixed = TRUE)[[1]]
      if (length(pr) == 2 && pr[1] %in% names(al$ov)) lines <- c(lines, paste0(al$ov[[pr[1]]], " | ", plab(key), "t", pr[2]))
    }
  }
  defined <- list()
  ints <- reg_k[vapply(spec$paths[reg_k], function(p) length(p$from) == 2, TRUE)]
  if (latent_scale != "var") for (w in lat_mods) lines <- c(lines, paste0(al$lv[[w]], " ~~ ", var_lab(w)))
  sd_expr <- function(w, g) {
    if (w %in% lat_mods && !var_free(w, g)) "1"
    else if (w %in% lat_mods) paste0("sqrt(vw", match(w, names(al$lv)), if (G > 1) paste0("_g", g) else "", ")")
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
      # Con una moderadora categórica, solo modera el efecto de la focal (no al revés).
      if (!is.null(p$cat_var) && x == p$from[2]) next
      if (p$to == y && x %in% p$from) out[[length(out) + 1]] <- list(w = setdiff(p$from, x)[1], lab = sem_label(spec, k, g, G), k = k)
    }
    out
  }
  sfx <- function(g) if (G > 1) paste0("_g", g) else ""
  levels3 <- c(lo = -1, mid = 0, hi = 1)
  # Interacciones con una moderadora categórica, agrupadas por (focal,
  # categórica, destino): sus efectos (uno por ficticia) y el centrado de cada
  # ficticia (su media si el producto es latente; 0 si no).
  cat_sets <- list()
  for (k in ints) {
    p <- spec$paths[[k]]
    if (is.null(p$cat_var)) next
    id <- paste(p$from[1], p$cat_var, p$to, sep = "\r")
    if (is.null(cat_sets[[id]])) cat_sets[[id]] <- list(id = length(cat_sets) + 1, focal = p$from[1], var = p$cat_var, to = p$to,
                                                         levels = spec$cat[[p$cat_var]]$levels, ks = integer(0), center = numeric(0))
    pr <- sem_product_of(al, p$from)
    dname <- p$from[2]
    cat_sets[[id]]$ks <- c(cat_sets[[id]]$ks, k)
    cat_sets[[id]]$center <- c(cat_sets[[id]]$center, if (isTRUE(pr$latent)) cat_mean[[dname]] %||% 0 else 0)
  }
  # Tramo x -> y moderado por una categórica: su conjunto (o NULL).
  cat_set_of <- function(x, y) { for (cs in cat_sets) if (cs$focal == x && cs$to == y) return(cs); NULL }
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
    # Moderadora categórica: efecto de la variable focal en cada categoría.
    # Con la ficticia centrada (productos latentes, doble centrado), el valor de
    # cada categoría es 1 o 0 menos la media de la ficticia.
    for (cs in cat_sets) {
      b1 <- lab_of(cs$focal, cs$to, g)
      for (j in seq_along(cs$levels)) {
        terms <- vapply(seq_along(cs$ks), function(n) {
          val <- (if (j == n + 1) 1 else 0) - cs$center[n]
          if (val == 0) "" else paste0(" + ", sem_label(spec, cs$ks[n], g, G), "*(", format(signif(val, 10), scientific = FALSE), ")")
        }, "")
        nm <- paste0("cc", cs$id, "_", j, sfx(g))
        lines <- c(lines, paste0(nm, " := ", if (is.na(b1)) "0" else b1, paste(terms, collapse = "")))
        defined[[length(defined) + 1]] <- list(name = nm, kind = "cat_simple", path = c(cs$focal, cs$to), mod = cs$var,
                                               level = cs$levels[j], group = g)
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
        # Mediación moderada por una categórica: el efecto indirecto en cada
        # categoría y, con un solo tramo moderado, la diferencia de cada
        # categoría con la de referencia.
        csl <- lapply(seq_len(length(pth) - 1), function(i) cat_set_of(pth[i], pth[i + 1]))
        cvars <- unique(unlist(lapply(csl, function(z) z$var)))
        if (length(cvars) == 1) {
          lvls <- spec$cat[[cvars]]$levels
          fac_at <- function(i, j) {
            cs <- csl[[i]]
            if (is.null(cs) || cs$var != cvars) return(links[i])
            terms <- vapply(seq_along(cs$ks), function(n) {
              val <- (if (j == n + 1) 1 else 0) - cs$center[n]
              if (val == 0) "" else paste0(" + ", sem_label(spec, cs$ks[n], g, G), "*(", format(signif(val, 10), scientific = FALSE), ")")
            }, "")
            paste0("(", links[i], paste(terms, collapse = ""), ")")
          }
          for (j in seq_along(lvls)) {
            cn <- paste0("cci", n, "_", j, sfx(g))
            lines <- c(lines, paste0(cn, " := ", paste(vapply(seq_along(links), function(i) fac_at(i, j), ""), collapse = "*")))
            defined[[length(defined) + 1]] <- list(name = cn, kind = "cat_cond_indirect", path = pth, mod = cvars, level = lvls[j], group = g)
          }
          modl <- which(!vapply(csl, is.null, TRUE))
          if (length(modl) == 1) {
            cs <- csl[[modl]]
            for (m in seq_along(cs$ks)) {
              cn <- paste0("cdi", n, "_", m, sfx(g))
              lines <- c(lines, paste0(cn, " := ", paste(c(sem_label(spec, cs$ks[m], g, G), links[-modl]), collapse = "*")))
              defined[[length(defined) + 1]] <- list(name = cn, kind = "cat_index_mm", path = pth, mod = cvars, level = lvls[m + 1],
                                                     ref = lvls[1], group = g)
            }
          }
        }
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
  list(syntax = paste(lines, collapse = "\n"), defined = defined, labels = sem_path_labels(spec), free_x = free_x)
}

# Identificación ------------------------------------------------------------
#
# Sin datos: el modelo está (localmente) identificado si la matriz de
# derivadas de las varianzas y covarianzas implicadas respecto de los
# parámetros libres tiene rango completo. Se evalúa numéricamente en dos
# puntos aleatorios de los parámetros. Los parámetros no identificados son los
# que intervienen en el espacio nulo de esa matriz.
sem_identification <- function(syntax, latent_scale = "first", seed = 1) {
  pt <- tryCatch(safe_lavaanify(syntax, model.type = "sem", auto = TRUE, fixed.x = FALSE, meanstructure = FALSE,
                                   int.ov.free = FALSE, int.lv.free = FALSE, std.lv = FALSE, auto.cov.y = FALSE, auto.cov.lv.x = FALSE,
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
                             "endogenous", "paths", "equalities", "exo_cov", "estimator", "missing", "boot", "n_boot", "boot_type",
                             "seed", "ci_level", "center", "group", "inv_level", "inv_free", "syntax",
                             "ord_categorical", "reference")
sem_key <- function(options) {
  x <- options[intersect(sem_spec_ids(), names(options))]
  # En proporción, como hasta la 0.2.5: los modelos ya estimados de los proyectos guardados siguen valiendo.
  if (is.numeric(x$ci_level)) x$ci_level <- x$ci_level / 100
  substr(rlang::hash(x), 1, 16)
}
