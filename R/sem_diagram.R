# Diagrama de un modelo de ecuaciones estructurales ------------------------
#
# Se dibuja con ggplot2 (hereda el estilo de los gráficos y se copia y exporta
# como cualquier figura). Las unidades son centímetros: la imagen tiene el
# tamaño del dibujo (reducido si no cabe), así que las posiciones de las
# variables se pueden pasar al navegador como fracciones de la imagen para
# la capa interactiva (arrastrar de una variable a otra crea un efecto).
#
# Colocación: exógenas a la izquierda, endógenas a la derecha y mediadoras en
# columnas intermedias según el camino más largo que llega a ellas (en
# X -> M1 -> M2 -> Y, M2 queda a la derecha de M1). Dentro de cada columna, el
# orden sigue la posición media de las variables que las predicen.

# Nombre en dos líneas si es largo (se corta en el espacio más centrado).
sem_wrap <- function(x, at = 14) {
  vapply(x, function(v) {
    if (nchar(v) <= at || !grepl(" ", v)) return(v)
    sp <- gregexpr(" ", v)[[1]]
    k <- sp[which.min(abs(sp - nchar(v) / 2))]
    paste0(substr(v, 1, k - 1), "\n", substr(v, k + 1, nchar(v)))
  }, "", USE.NAMES = FALSE)
}
sem_width <- function(label) max(nchar(strsplit(label, "\n", fixed = TRUE)[[1]]))

sem_layout <- function(spec, show_items = TRUE, cw = .215, pos = list()) {
  roles <- spec$roles
  vars <- spec$vars
  if (!length(vars)) return(NULL)
  is_lat <- vars %in% names(spec$latents)
  role_of <- stats::setNames(ifelse(vars %in% roles$exo, "exo", ifelse(vars %in% roles$med, "med", "endo")), vars)
  reg <- Filter(function(p) p$type == "reg", spec$paths)
  preds <- function(v) unique(unlist(lapply(Filter(function(p) p$to == v, reg), `[[`, "from")))
  # Columna de cada variable.
  med <- roles$med
  level <- stats::setNames(rep(NA_integer_, length(med)), med)
  lev <- function(m, seen = character(0)) {
    if (!is.na(level[[m]])) return(level[[m]])
    if (m %in% seen) return(1L)
    pm <- intersect(preds(m), med)
    l <- if (length(pm)) 1L + max(vapply(pm, lev, 1L, seen = c(seen, m))) else 1L
    level[[m]] <<- l
    l
  }
  for (m in med) lev(m)
  n_med_cols <- if (length(med)) max(level) else 0L
  col <- stats::setNames(integer(length(vars)), vars)
  col[roles$exo] <- 0L
  if (length(med)) col[med] <- level[med]
  col[roles$endo] <- n_med_cols + 1L
  # Tamaño de cada caja (cm).
  dims <- function(v, lat) {
    lab <- sem_wrap(v); two <- grepl("\n", lab, fixed = TRUE); n <- sem_width(lab)
    if (lat) c(w = max(2.3, n * cw * 1.12 + 1.1), h = if (two) 1.6 else 1.2)
    else c(w = max(1.9, n * cw + .7), h = if (two) 1.3 else .85)
  }
  item_dims <- function(it) c(w = max(1.25, nchar(it) * cw * .88 + .45), h = .68)
  nodes <- data.frame(name = vars, latent = is_lat, role = unname(role_of), col = unname(col[vars]),
                      w = vapply(seq_along(vars), function(i) dims(vars[i], is_lat[i])[["w"]], 1),
                      h = vapply(seq_along(vars), function(i) dims(vars[i], is_lat[i])[["h"]], 1),
                      x = 0, y = 0, stringsAsFactors = FALSE)
  items_of <- function(v) if (show_items && v %in% names(spec$latents)) spec$latents[[v]] else character(0)
  item_side <- function(v) switch(role_of[[v]], exo = "left", endo = "right", "top")
  block <- function(i) {
    v <- nodes$name[i]; it <- items_of(v)
    if (!length(it)) return(nodes$h[i])
    ih <- item_dims("")[["h"]]
    if (item_side(v) == "top") nodes$h[i] + ih + 1.15 else max(nodes$h[i], length(it) * (ih + .22) - .22)
  }
  # Columnas: x de izquierda a derecha.
  ncol <- max(nodes$col) + 1L
  gap <- 2.3
  x <- 0
  item_w_max <- function(vs) {
    it <- unlist(lapply(vs, items_of))
    if (length(it)) max(vapply(it, function(z) item_dims(z)[["w"]], 1)) else 0
  }
  left_items <- item_w_max(nodes$name[nodes$role == "exo" & nodes$latent])
  x <- if (left_items > 0) left_items + 1.3 else 0
  col_x <- numeric(ncol)
  for (k in seq_len(ncol) - 1L) {
    in_col <- nodes$col == k
    wmax <- if (any(in_col)) max(nodes$w[in_col]) else 2
    # Una mediadora latente con los ítems encima necesita el ancho de su fila de ítems.
    tops <- nodes$name[in_col & nodes$latent & nodes$role == "med"]
    for (v in tops) {
      it <- items_of(v)
      if (length(it)) wmax <- max(wmax, sum(vapply(it, function(z) item_dims(z)[["w"]], 1)) + .25 * (length(it) - 1))
    }
    col_x[k + 1] <- x + wmax / 2
    x <- x + wmax + gap
  }
  nodes$x <- col_x[nodes$col + 1]
  # Dentro de cada columna: orden y altura.
  for (k in seq_len(ncol) - 1L) {
    idx <- which(nodes$col == k)
    if (!length(idx)) next
    if (k > 0) {
      bary <- vapply(idx, function(i) {
        p <- preds(nodes$name[i]); p <- p[p %in% nodes$name[nodes$col < k]]
        if (length(p)) mean(nodes$y[match(p, nodes$name)]) else 0
      }, 1)
      idx <- idx[order(-bary, seq_along(idx))]
    }
    bh <- vapply(idx, block, 1)
    total <- sum(bh) + .85 * (length(idx) - 1)
    top <- total / 2
    for (j in seq_along(idx)) {
      i <- idx[j]
      if (length(items_of(nodes$name[i])) && item_side(nodes$name[i]) == "top") {
        nodes$y[i] <- top - bh[j] + nodes$h[i] / 2
      } else nodes$y[i] <- top - bh[j] / 2
      top <- top - bh[j] - .85
    }
  }
  # Una columna de mediadoras que salta un efecto directo (de una columna
  # anterior a una posterior) sube, para que la flecha no la atraviese
  # (el triángulo de la mediación).
  if (ncol > 2) for (k in 1:(ncol - 2)) {
    skip <- any(vapply(reg, function(p) {
      if (length(p$from) != 1) return(FALSE)
      cf <- nodes$col[match(p$from, nodes$name)]; ct <- nodes$col[match(p$to, nodes$name)]
      !is.na(cf) && !is.na(ct) && cf < k && ct > k
    }, TRUE))
    if (skip) {
      in_col <- nodes$col == k
      nb <- nodes$col != k
      lift <- max(nodes$h[nb]) / 2 + max(nodes$h[in_col]) / 2 + .45
      nodes$y[in_col] <- nodes$y[in_col] + lift
    }
  }
  # Posiciones movidas a mano (desplazamiento en cm desde la automática).
  for (v in intersect(names(pos), nodes$name)) {
    d <- as.numeric(unlist(pos[[v]]))
    if (length(d) == 2 && all(is.finite(d))) { i <- match(v, nodes$name); nodes$x[i] <- nodes$x[i] + d[1]; nodes$y[i] <- nodes$y[i] + d[2] }
  }
  # Ítems.
  items <- list()
  for (i in which(nodes$latent)) {
    v <- nodes$name[i]; it <- items_of(v)
    if (!length(it)) next
    d <- t(vapply(it, item_dims, c(w = 1, h = 1)))
    side <- item_side(v)
    if (side == "top") {
      tw <- sum(d[, "w"]) + .25 * (length(it) - 1)
      xs <- nodes$x[i] - tw / 2 + cumsum(d[, "w"] + .25) - .25 - d[, "w"] / 2
      ys <- rep(nodes$y[i] + nodes$h[i] / 2 + 1.15 + d[1, "h"] / 2, length(it))
    } else {
      span <- length(it) * (d[1, "h"] + .22) - .22
      ys <- nodes$y[i] + span / 2 - (seq_along(it) - 1) * (d[1, "h"] + .22) - d[1, "h"] / 2
      xs <- if (side == "left") rep(nodes$x[i] - nodes$w[i] / 2 - 1.3 - max(d[, "w"]) / 2, length(it))
            else rep(nodes$x[i] + nodes$w[i] / 2 + 1.3 + max(d[, "w"]) / 2, length(it))
    }
    items[[length(items) + 1]] <- data.frame(name = it, latent = v, side = side, x = xs, y = ys, w = d[, "w"], h = d[, "h"],
                                             stringsAsFactors = FALSE)
  }
  items <- if (length(items)) do.call(rbind, items) else
    data.frame(name = character(0), latent = character(0), side = character(0), x = numeric(0), y = numeric(0),
               w = numeric(0), h = numeric(0), stringsAsFactors = FALSE)
  rownames(items) <- NULL
  # Indicadores movidos a mano (clave "<latente>::<ítem>"; se mueven también con su latente).
  if (nrow(items)) for (r in seq_len(nrow(items))) {
    d <- as.numeric(unlist(pos[[paste0(items$latent[r], "::", items$name[r])]]))
    if (length(d) == 2 && all(is.finite(d))) { items$x[r] <- items$x[r] + d[1]; items$y[r] <- items$y[r] + d[2] }
  }
  list(nodes = nodes, items = items)
}

# Punto del borde de una caja (rectángulo o elipse) en la dirección de (tx, ty).
sem_border <- function(x, y, w, h, ellipse, tx, ty) {
  dx <- tx - x; dy <- ty - y
  if (abs(dx) < 1e-9 && abs(dy) < 1e-9) return(c(x, y))
  if (ellipse) {
    a <- w / 2; b <- h / 2
    t <- 1 / sqrt((dx / a)^2 + (dy / b)^2)
  } else {
    t <- min(if (abs(dx) > 1e-9) (w / 2) / abs(dx) else Inf, if (abs(dy) > 1e-9) (h / 2) / abs(dy) else Inf)
  }
  c(x + dx * t, y + dy * t)
}

# Dibujo. `coef`: lista con los valores que se escriben en las flechas
# (por clave: "reg:<desde>><hacia>", "load:<latente>><ítem>", "cov:<a>|<b>")
# y `r2` (por variable). `exo_draw`: las covarianzas entre las exógenas, en gris
# ("faint"), en negro ("normal") o sin dibujar ("none"). `bad`: claves en rojo (no identificadas) y `bad_nodes`.
sem_diagram <- function(spec, show_items = TRUE, coef = list(), r2 = list(), bad = character(0), bad_nodes = character(0),
                        lang = "es", max_width = 19, pos = list(), exo_draw = "faint") {
  style <- current_style()
  cw <- style$size * .0196
  lay <- sem_layout(spec, show_items, cw, pos)
  if (is.null(lay)) return(NULL)
  nodes <- lay$nodes; items <- lay$items
  ink <- "black"; red <- "#c0392b"; grey <- "#5f6670"
  faint <- "#c2c8ce"; faint_text <- "#848d96"
  segs <- list(); labs <- list(); curves <- list()
  # Curvatura de un arco (covarianza o correlación entre errores): la de
  # partida por el factor guardado al arrastrarlo en el modo Mover
  # (`.sem_pos[["~<clave>"]]`, 0.1.12), sin cambiar de lado.
  bend <- function(key, c0) {
    m <- suppressWarnings(as.numeric(unlist(pos[[paste0("~", key)]]))[1])
    if (length(m) != 1 || !is.finite(m)) m <- 1
    sign(c0 * m) * min(1.6, max(.04, abs(c0 * m)))
  }
  moved <- function(key) !is.null(pos[[paste0("~", key)]])
  # Centro de un arco: el de la cuerda, desplazado en su perpendicular.
  apex <- function(p1, p2, cv) {
    d <- p2 - p1; len <- sqrt(sum(d^2))
    if (len < 1e-9) return(p1)
    (p1 + p2) / 2 + sign(cv) * len * abs(cv) / 2 * c(d[2], -d[1]) / len
  }
  # Un arco no debe pasar por detrás de otra variable (parecería cortado): se
  # prueba la curvatura de partida y, si tropieza, las más parecidas, en los dos
  # lados. Las que se han movido a mano no se tocan.
  hits <- function(p1, p2, cv, skip) {
    ap <- apex(p1, p2, cv) - (p1 + p2) / 2; tt <- seq(.04, .96, length.out = 47)
    x <- p1[1] + (p2[1] - p1[1]) * tt + 4 * tt * (1 - tt) * ap[1]; y <- p1[2] + (p2[2] - p1[2]) * tt + 4 * tt * (1 - tt) * ap[2]
    o <- nodes[!nodes$name %in% skip, , drop = FALSE]
    any(vapply(seq_len(nrow(o)), function(i) any(abs(x - o$x[i]) < o$w[i] / 2 + .1 & abs(y - o$y[i]) < o$h[i] / 2 + .1), TRUE))
  }
  # Sitio del valor de un arco: su centro o, si pisa una variable, un ítem u otro
  # valor, el punto libre más cercano a lo largo del arco.
  label_spot <- function(p1, p2, cv, txt) {
    ap <- apex(p1, p2, cv) - (p1 + p2) / 2; w <- nchar(txt) * cw * .84; h <- .36
    bx <- rbind(nodes[c("x", "y", "w", "h")], items[c("x", "y", "w", "h")],
                if (length(labs)) do.call(rbind, lapply(labs, function(l) data.frame(x = l$x, y = l$y, w = nchar(l$label) * cw * .84, h = h))))
    for (t in c(.5, .45, .55, .4, .6, .35, .65, .3, .7, .25, .75, .2, .8)) {
      at <- p1 + (p2 - p1) * t + 4 * t * (1 - t) * ap
      if (!any(abs(at[1] - bx$x) < (bx$w + w) / 2 & abs(at[2] - bx$y) < (bx$h + h) / 2)) return(at)
    }
    apex(p1, p2, cv)
  }
  clear_bend <- function(p1, p2, c0, skip) {
    try <- c(1, 1.3, 1.7, 2.2, .7, .4, .15, -.15, -.4, -.7, -1, 2.8, -1.4, -2) * c0
    for (cv in try) if (!hits(p1, p2, cv, skip)) return(cv)
    c0
  }
  box <- function(name) {
    i <- match(name, nodes$name)
    if (!is.na(i)) return(list(x = nodes$x[i], y = nodes$y[i], w = nodes$w[i], h = nodes$h[i], e = nodes$latent[i]))
    NULL
  }
  add_seg <- function(a, b, key, t_lab = .5) {
    p1 <- sem_border(a$x, a$y, a$w, a$h, a$e, b$x, b$y)
    p2 <- sem_border(b$x, b$y, b$w, b$h, b$e, a$x, a$y)
    colr <- if (key %in% bad) red else ink
    segs[[length(segs) + 1]] <<- data.frame(x = p1[1], y = p1[2], xend = p2[1], yend = p2[2], colour = colr)
    if (!is.null(coef[[key]]))
      labs[[length(labs) + 1]] <<- data.frame(x = p1[1] + (p2[1] - p1[1]) * t_lab, y = p1[2] + (p2[2] - p1[2]) * t_lab,
                                             label = coef[[key]], colour = colr)
  }
  # Cargas.
  for (r in seq_len(nrow(items))) {
    a <- box(items$latent[r])
    b <- list(x = items$x[r], y = items$y[r], w = items$w[r], h = items$h[r], e = FALSE)
    add_seg(a, b, paste0("load:", items$latent[r], ">", items$name[r]), .62)
  }
  # Efectos directos (y sus extremos, para soltar una moderadora encima en el navegador).
  edges <- list()
  # Lo que se puede seleccionar en el navegador (para quitarlo con Supr): cada
  # efecto, covarianza y correlación entre errores, con su clave y un tramo.
  picks <- list()
  for (p in Filter(function(p) p$type == "reg", spec$paths)) {
    if (length(p$from) != 1) next
    a <- box(p$from); b <- box(p$to)
    if (is.null(a) || is.null(b)) next
    edges[[length(edges) + 1]] <- list(from = p$from, to = p$to,
                                       p1 = sem_border(a$x, a$y, a$w, a$h, a$e, b$x, b$y), p2 = sem_border(b$x, b$y, b$w, b$h, b$e, a$x, a$y))
    # Si el efecto salta columnas, la etiqueta va cerca del origen (en el
    # centro caería junto a la mediadora que salta).
    skip <- abs(nodes$col[match(p$to, nodes$name)] - nodes$col[match(p$from, nodes$name)]) > 1
    add_seg(a, b, paste0("reg:", p$from, ">", p$to), if (skip) .27 else .5)
    picks[[length(picks) + 1]] <- list(key = paste0("reg:", p$from, ">", p$to), p1 = edges[[length(edges)]]$p1, p2 = edges[[length(edges)]]$p2)
  }
  # Interacciones: flecha de la moderadora al centro del efecto que modera. Si
  # se ha quitado el efecto moderado (X → Y) o el de la moderadora (W → Y), se
  # dibuja discontinuo, con punta abierta (efecto fijado en 0).
  dashed <- list()
  for (p in Filter(function(p) p$type == "reg" && length(p$from) == 2, spec$paths)) {
    a <- box(p$from[1]); w <- box(p$from[2]); b <- box(p$to)
    if (is.null(a) || is.null(w) || is.null(b)) next
    p1 <- sem_border(a$x, a$y, a$w, a$h, a$e, b$x, b$y)
    p2 <- sem_border(b$x, b$y, b$w, b$h, b$e, a$x, a$y)
    has_main <- any(vapply(spec$paths, function(q) q$type == "reg" && length(q$from) == 1 && q$from == p$from[1] && q$to == p$to, TRUE))
    # Efecto principal quitado: no se dibuja (Pablo, 19-12: una raya para un
    # efecto quitado confunde; basta con el aviso). Queda su zona invisible,
    # para poder soltar otra vez la moderadora o volver a dibujar el efecto.
    if (!has_main) edges[[length(edges) + 1]] <- list(from = p$from[1], to = p$to, p1 = p1, p2 = p2, dashed = TRUE)
    mid <- (p1 + p2) / 2
    s1 <- sem_border(w$x, w$y, w$w, w$h, w$e, mid[1], mid[2])
    key <- paste0("reg:", paste(p$from, collapse = " \u00d7 "), ">", p$to)
    picks[[length(picks) + 1]] <- list(key = key, p1 = s1, p2 = mid)
    colr <- if (key %in% bad) red else ink
    segs[[length(segs) + 1]] <- data.frame(x = s1[1], y = s1[2], xend = mid[1], yend = mid[2], colour = colr)
    if (!is.null(coef[[key]]))
      labs[[length(labs) + 1]] <- data.frame(x = s1[1] + (mid[1] - s1[1]) * .5, y = s1[2] + (mid[2] - s1[2]) * .5,
                                             label = paste0("\u00d7 ", coef[[key]]), colour = colr)
  }
  dashed <- if (length(dashed)) do.call(rbind, dashed) else NULL
  # Covarianzas: arcos por el lado izquierdo (exógenas) o derecho (las demás).
  cov_pairs <- lapply(Filter(function(p) p$type == "cov", spec$paths), function(p) c(p$from, p$to))
  exo <- spec$roles$exo
  if (length(exo) > 1 && !isFALSE(spec$exo_cov)) {
    cb <- utils::combn(exo, 2)
    off <- vapply(spec$nocov %||% list(), paste, "", collapse = "|")
    ex_pairs <- Filter(function(pr) !paste(sort(pr), collapse = "|") %in% off, lapply(seq_len(ncol(cb)), function(j) cb[, j]))
    cov_pairs <- c(ex_pairs, Filter(function(pr) !all(pr %in% exo), cov_pairs))
  }
  n_exo_cov <- sum(vapply(cov_pairs, function(pr) all(pr %in% exo), TRUE))
  for (pr in cov_pairs) {
    is_exo <- all(pr %in% exo)
    # Sin dibujar, salvo las que no estén identificadas (en rojo).
    if (is_exo && exo_draw == "none" && !paste0("cov:", paste(sort(pr), collapse = "|")) %in% bad) next
    a <- box(pr[1]); b <- box(pr[2])
    if (is.null(a) || is.null(b)) next
    # Sin endógenas, la derecha está libre: los arcos no pisan los indicadores.
    left <- all(pr %in% exo) && length(c(spec$roles$med, spec$roles$endo)) > 0
    if (a$y < b$y) { tmp <- a; a <- b; b <- tmp }
    sx <- if (left) -1 else 1
    p1 <- c(a$x + sx * a$w / 2, a$y); p2 <- c(b$x + sx * b$w / 2, b$y)
    if (abs(a$x - b$x) > 1e-6) { p1 <- sem_border(a$x, a$y, a$w, a$h, a$e, b$x, b$y); p2 <- sem_border(b$x, b$y, b$w, b$h, b$e, a$x, a$y) }
    key <- paste0("cov:", paste(sort(pr), collapse = "|"))
    colr <- if (key %in% bad) red else if (is_exo && exo_draw == "faint") faint else ink
    dist <- sqrt(sum((p1 - p2)^2))
    c0 <- if (left) .35 else -.35
    cv <- if (moved(key)) bend(key, c0) else clear_bend(p1, p2, c0, pr)
    dp <- dist * abs(cv) / 2; ap <- apex(p1, p2, cv)
    curves[[length(curves) + 1]] <- data.frame(x = p1[1], y = p1[2], xend = p2[1], yend = p2[2], colour = colr,
                                               curv = cv, depth = dp, top = FALSE)
    picks[[length(picks) + 1]] <- list(key = key, p1 = (p1 + p2) / 2, p2 = ap, curve = TRUE, m = cv / c0)
    if (!is.null(coef[[key]])) {
      lb <- label_spot(p1, p2, cv, coef[[key]])
      labs[[length(labs) + 1]] <- data.frame(x = lb[1], y = lb[2], label = coef[[key]], colour = if (colr == faint) faint_text else colr)
    }
  }
  # Correlaciones entre errores de los ítems.
  err_labs <- list()
  for (e in spec$errors) {
    pr <- strsplit(e, " \u2013 ", fixed = TRUE)[[1]]
    ia <- match(pr[1], items$name); ib <- match(pr[2], items$name)
    if (length(pr) != 2 || is.na(ia) || is.na(ib)) next
    side <- items$side[ia]
    if (side == "top") {
      p1 <- c(items$x[ia], items$y[ia] + items$h[ia] / 2); p2 <- c(items$x[ib], items$y[ib] + items$h[ib] / 2)
    } else {
      sx <- if (side == "left") -1 else 1
      p1 <- c(items$x[ia] + sx * items$w[ia] / 2, items$y[ia]); p2 <- c(items$x[ib] + sx * items$w[ib] / 2, items$y[ib])
    }
    if (p1[2] < p2[2] || (side == "top" && p1[1] > p2[1])) { tmp <- p1; p1 <- p2; p2 <- tmp }
    ekey <- paste0("err:", paste(sort(pr), collapse = "|"))
    # El valor y el rojo de «no identificada» llegan con la clave de las covarianzas.
    ckey <- sub("^err:", "cov:", ekey); colr <- if (ckey %in% bad) red else ink
    c0 <- if (side == "left") .4 else -.4
    cv <- bend(ekey, c0)
    dd <- sqrt(sum((p1 - p2)^2)) * abs(cv) / 2; ap <- apex(p1, p2, cv)
    curves[[length(curves) + 1]] <- data.frame(x = p1[1], y = p1[2], xend = p2[1], yend = p2[2], colour = colr,
                                               curv = cv, depth = dd, top = side == "top")
    picks[[length(picks) + 1]] <- list(key = ekey, p1 = (p1 + p2) / 2, p2 = ap, curve = TRUE, m = cv / c0)
    # El valor, por fuera del arco (entre ítems seguidos no cabe encima).
    if (!is.null(coef[[ckey]])) {
      tw <- nchar(coef[[ckey]]) * cw * .84
      lb <- if (side == "top") c(ap[1], ap[2] + .24) else c(ap[1] + (if (side == "left") -1 else 1) * (tw / 2 + .12), ap[2])
      # Si pisa el de otra correlación, más afuera.
      for (o in err_labs) if (side == "top") { if (abs(o$x - lb[1]) < (o$w + tw) / 2 && abs(o$y - lb[2]) < .38) lb[2] <- o$y + .4 }
        else if (abs(o$y - lb[2]) < .38 && abs(o$x - lb[1]) < (o$w + tw) / 2) lb[1] <- o$x + (if (side == "left") -1 else 1) * ((o$w + tw) / 2 + .1)
      err_labs[[length(err_labs) + 1]] <- list(x = lb[1], y = lb[2], w = tw)
      labs[[length(labs) + 1]] <- data.frame(x = lb[1], y = lb[2], label = coef[[ckey]], colour = colr)
    }
  }
  segs <- if (length(segs)) do.call(rbind, segs) else NULL
  labs <- if (length(labs)) do.call(rbind, labs) else NULL
  curves <- if (length(curves)) do.call(rbind, curves) else NULL
  # R² bajo las mediadoras y endógenas.
  r2_lab <- NULL
  for (v in names(r2)) {
    i <- match(v, nodes$name)
    if (is.na(i)) next
    r2_lab <- rbind(r2_lab, data.frame(x = nodes$x[i], y = nodes$y[i] - nodes$h[i] / 2 - .32, label = r2[[v]]))
  }
  # Límites del dibujo.
  ext <- rbind(data.frame(x0 = nodes$x - nodes$w / 2, x1 = nodes$x + nodes$w / 2, y0 = nodes$y - nodes$h / 2, y1 = nodes$y + nodes$h / 2),
               if (nrow(items)) data.frame(x0 = items$x - items$w / 2, x1 = items$x + items$w / 2, y0 = items$y - items$h / 2,
                                           y1 = items$y + items$h / 2))
  xmin <- min(ext$x0); xmax <- max(ext$x1); ymin <- min(ext$y0); ymax <- max(ext$y1)
  if (!is.null(curves)) {
    sd <- !curves$top
    if (any(curves$curv > 0 & sd)) xmin <- min(xmin, min(pmin(curves$x, curves$xend)[curves$curv > 0 & sd] - curves$depth[curves$curv > 0 & sd]))
    if (any(curves$curv < 0 & sd)) xmax <- max(xmax, max(pmax(curves$x, curves$xend)[curves$curv < 0 & sd] + curves$depth[curves$curv < 0 & sd]))
    ymax <- max(ymax, max(c(curves$y, curves$yend) + ifelse(curves$top, curves$depth, 0)) + .3)
    tp <- curves$top
    if (any(tp)) { xmin <- min(xmin, min(pmin(curves$x, curves$xend)[tp])); xmax <- max(xmax, max(pmax(curves$x, curves$xend)[tp])) }
  }
  for (o in err_labs) { xmin <- min(xmin, o$x - o$w / 2); xmax <- max(xmax, o$x + o$w / 2); ymax <- max(ymax, o$y + .2) }
  # Con arcos inclinados, el centro puede quedar más abajo o más a un lado.
  for (e in Filter(function(e) isTRUE(e$curve), picks)) { xmin <- min(xmin, e$p2[1]); xmax <- max(xmax, e$p2[1]); ymin <- min(ymin, e$p2[2]); ymax <- max(ymax, e$p2[2]) }
  if (!is.null(r2_lab)) ymin <- min(ymin, min(r2_lab$y) - .25)
  xmin <- xmin - .35; xmax <- xmax + .35; ymin <- ymin - .3; ymax <- ymax + .3
  width <- xmax - xmin; height <- ymax - ymin
  k <- min(1, max_width / width)
  ts <- function(mm) text_size(mm, style) * k
  lw <- .45 * max(k, .6)
  arrow <- grid::arrow(length = grid::unit(2.1 * max(k, .6), "mm"), type = "closed", angle = 22)
  # Formas.
  ell <- do.call(rbind, lapply(which(nodes$latent), function(i) {
    t <- seq(0, 2 * pi, length.out = 73)
    data.frame(id = nodes$name[i], x = nodes$x[i] + nodes$w[i] / 2 * cos(t), y = nodes$y[i] + nodes$h[i] / 2 * sin(t),
               colour = if (nodes$name[i] %in% bad_nodes) red else ink)
  }))
  rects <- rbind(
    if (any(!nodes$latent)) data.frame(x0 = nodes$x - nodes$w / 2, x1 = nodes$x + nodes$w / 2, y0 = nodes$y - nodes$h / 2,
                                       y1 = nodes$y + nodes$h / 2, colour = ifelse(nodes$name %in% bad_nodes, red, ink))[!nodes$latent, ],
    if (nrow(items)) data.frame(x0 = items$x - items$w / 2, x1 = items$x + items$w / 2, y0 = items$y - items$h / 2,
                                y1 = items$y + items$h / 2, colour = ink))
  g <- ggplot2::ggplot()
  # Los arcos, detrás de las variables y de los efectos (Pablo, 26-12).
  if (!is.null(curves)) for (r in order(curves$colour != faint))
    g <- g + ggplot2::geom_curve(data = curves[r, ], ggplot2::aes(.data$x, .data$y, xend = .data$xend, yend = .data$yend,
                                                                  colour = I(.data$colour)),
                                 curvature = curves$curv[r], linewidth = lw * .9,
                                 arrow = grid::arrow(length = grid::unit(1.8 * max(k, .6), "mm"), type = "closed", angle = 22, ends = "both"))
  if (!is.null(rects) && nrow(rects))
    g <- g + ggplot2::geom_rect(data = rects, ggplot2::aes(xmin = .data$x0, xmax = .data$x1, ymin = .data$y0, ymax = .data$y1,
                                                           colour = I(.data$colour)), fill = "white", linewidth = lw)
  if (!is.null(ell))
    g <- g + ggplot2::geom_polygon(data = ell, ggplot2::aes(.data$x, .data$y, group = .data$id, colour = I(.data$colour)),
                                   fill = "white", linewidth = lw)
  if (!is.null(dashed))
    g <- g + ggplot2::geom_segment(data = dashed, ggplot2::aes(.data$x, .data$y, xend = .data$xend, yend = .data$yend),
                                   colour = ink, linewidth = lw, linetype = "42",
                                   arrow = grid::arrow(length = grid::unit(2.2 * max(k, .6), "mm"), type = "open", angle = 22))
  if (!is.null(segs))
    g <- g + ggplot2::geom_segment(data = segs, ggplot2::aes(.data$x, .data$y, xend = .data$xend, yend = .data$yend,
                                                             colour = I(.data$colour)), linewidth = lw, arrow = arrow)
  nodes$label <- sem_wrap(nodes$name)
  g <- g + ggplot2::geom_text(data = nodes, ggplot2::aes(.data$x, .data$y, label = .data$label, lineheight = .9,
                                                         colour = I(ifelse(.data$name %in% bad_nodes, red, ink))), size = ts(3.7))
  if (nrow(items)) g <- g + ggplot2::geom_text(data = items, ggplot2::aes(.data$x, .data$y, label = .data$name), size = ts(3.2), colour = ink)
  if (!is.null(labs))
    g <- g + do.call(ggplot2::geom_label, c(
      list(data = labs, ggplot2::aes(.data$x, .data$y, label = .data$label, colour = I(.data$colour)),
           size = ts(3.1), fill = "white", label.padding = grid::unit(.6, "mm")), label_no_border()))
  if (!is.null(r2_lab))
    g <- g + ggplot2::geom_text(data = r2_lab, ggplot2::aes(.data$x, .data$y, label = .data$label), size = ts(2.9), colour = grey)
  g <- g + ggplot2::coord_cartesian(xlim = c(xmin, xmax), ylim = c(ymin, ymax), expand = FALSE, clip = "off") +
    ggplot2::theme_void() + ggplot2::theme(plot.margin = ggplot2::margin(0, 0, 0, 0))
  # Posiciones de las variables (fracciones de la imagen) para el navegador.
  hot <- lapply(seq_len(nrow(nodes)), function(i) list(
    name = nodes$name[i], role = nodes$role[i],
    x = (nodes$x[i] - nodes$w[i] / 2 - xmin) / width, y = (ymax - nodes$y[i] - nodes$h[i] / 2) / height,
    w = nodes$w[i] / width, h = nodes$h[i] / height))
  hot_items <- lapply(seq_len(nrow(items)), function(i) list(
    name = paste0(items$latent[i], "::", items$name[i]), item = items$name[i], latent = items$latent[i],
    x = (items$x[i] - items$w[i] / 2 - xmin) / width, y = (ymax - items$y[i] - items$h[i] / 2) / height,
    w = items$w[i] / width, h = items$h[i] / height))
  fx <- function(v) (v - xmin) / width; fy <- function(v) (ymax - v) / height
  hot_edges <- lapply(edges, function(e) list(from = e$from, to = e$to, x1 = fx(e$p1[1]), y1 = fy(e$p1[2]), x2 = fx(e$p2[1]), y2 = fy(e$p2[2])))
  hot_picks <- lapply(picks, function(e) list(key = e$key, curve = isTRUE(e$curve), m = e$m %||% 1, x1 = fx(e$p1[1]), y1 = fy(e$p1[2]),
                                              x2 = fx(e$p2[1]), y2 = fy(e$p2[2])))
  list(plot = g, width = width * k / 2.54, height = height * k / 2.54, nodes = hot, items = hot_items, edges = hot_edges,
       picks = hot_picks, wcm = width, hcm = height, n_exo_cov = n_exo_cov)
}

# Posiciones movidas a mano cuando una variable cambia de columna al añadir o
# quitar efectos (Pablo, 19-12): la variable movida se queda donde estaba; las
# demás se colocan solas según los efectos.
sem_keep_moved <- function(old_opts, new_opts) {
  pos <- new_opts[[".sem_pos"]]
  if (!length(pos)) return(new_opts)
  lo <- tryCatch(sem_layout(sem_spec(old_opts), pos = pos)$nodes, error = function(e) NULL)
  ln <- tryCatch(sem_layout(sem_spec(new_opts), pos = list())$nodes, error = function(e) NULL)
  if (is.null(lo) || is.null(ln)) return(new_opts)
  for (v in intersect(names(pos), intersect(lo$name, ln$name))) {
    i <- match(v, lo$name); j <- match(v, ln$name)
    if (lo$col[i] != ln$col[j]) pos[[v]] <- round(c(lo$x[i] - ln$x[j], lo$y[i] - ln$y[j]), 2)
  }
  new_opts[[".sem_pos"]] <- pos
  new_opts
}
