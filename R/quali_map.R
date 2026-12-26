# Análisis cualitativo: mapa de códigos -----------------------------------------------------
#
# El mapa es del investigador: elige qué códigos entran, los coloca y dibuja
# las relaciones entre ellos. Las relaciones entre segmentos son su respaldo.
# Las medidas de las cajas y las curvas son las mismas en el navegador
# (quali.js, mapBox y mapCurve) y en la figura (quali_map_plot()).

quali_map_box <- function(name) {
  lines <- strsplit(quali_wrap(name, 22), "\n", fixed = TRUE)[[1]]
  c(w = max(84, 7.4 * max(nchar(lines)) + 26), h = 16 * length(lines) + 16)
}

# Colocación automática: una columna por categoría, con sus códigos debajo.
quali_map_layout <- function(q, ids) {
  tree <- quali_tree(q)
  ids <- tree$id[tree$id %in% ids]
  if (!length(ids)) return(list())
  top <- vapply(ids, function(i) { while (nzchar(q$codes[[i]]$parent)) i <- q$codes[[i]]$parent; i }, "")
  cols <- unique(top)
  # Los códigos sueltos comparten columna, de cuatro en cuatro.
  alone <- cols[vapply(cols, function(k) sum(top == k) == 1, TRUE)]
  block <- c(as.list(setdiff(cols, alone)), if (length(alone)) unname(split(alone, (seq_along(alone) - 1) %/% 4)))
  out <- list()
  for (j in seq_along(block)) {
    k <- ids[top %in% block[[j]]]
    for (i in seq_along(k)) out[[k[i]]] <- c(130 + (j - 1) * 250, 50 + (i - 1) * 90 + 30 * (j %% 2))
  }
  out[ids]
}

# Añade códigos al mapa sin mover los que ya están: en el primer hueco
# de las tres columnas de la izquierda, que siempre se ven.
quali_map_add <- function(q, ids) {
  map <- q$map
  if (!length(map)) return(quali_map_layout(q, ids))
  for (i in ids) {
    taken <- do.call(rbind, map)
    done <- FALSE
    for (y in seq(50, 6000, by = 90)) {
      for (x in seq(130, 630, by = 250)) if (!any(abs(taken[, 1] - x) < 180 & abs(taken[, 2] - y) < 60)) { map[[i]] <- c(x, y); done <- TRUE; break }
      if (done) break
    }
  }
  map
}

# Códigos a los que se refiere cada extremo de una relación entre segmentos: el
# especificado o, si no se indicó, los del segmento. Sin especificar, los
# códigos con escala no cuentan si hay otros (califican, no son el tema).
quali_link_codes <- function(q, segment, code) {
  if (nzchar(code)) return(code)
  k <- q$codings$code[q$codings$segment == segment]
  plain <- k[!quali_kinds(q, k)]
  if (length(plain)) plain else k
}

# Relaciones entre segmentos que van de un código (o los que contiene) a otro.
# `same`: si son del mismo tipo que la del mapa (su respaldo) o de otro.
quali_map_support <- function(q, i) {
  m <- q$code_links[i, ]
  a <- quali_descendants(q, m$from); b <- quali_descendants(q, m$to)
  l <- q$links
  hit <- vapply(seq_len(nrow(l)), function(j) {
    f <- quali_link_codes(q, l$from[j], l$from_code[j]); t <- quali_link_codes(q, l$to[j], l$to_code[j])
    fwd <- any(f %in% a) && any(t %in% b)
    fwd || (!q$link_types[[l$type[j]]]$directed && any(f %in% b) && any(t %in% a))
  }, TRUE)
  data.frame(link = l$id[hit], same = l$type[hit] == m$type, stringsAsFactors = FALSE)
}

# Curva de una relación: de borde a borde de las cajas, con una flecha por cada
# relación entre los mismos dos códigos. Devuelve los tres puntos de la curva
# cuadrática (inicio, control y fin). `by`, si se ha movido a mano, c(dx, dy):
# por dónde pasa su punto medio (quali_model.R).
quali_map_curve <- function(p, q, bp, bq, bow, by = c(NA, NA)) {
  d <- q - p; len <- max(1, sqrt(sum(d^2)))
  # La normal, siempre hacia el mismo lado de la pareja, para que se separen.
  n <- c(-d[2], d[1]) / len
  ctrl <- (p + q) / 2 + n * bow
  edge <- function(from, box) {
    v <- ctrl - from
    s <- min(if (v[1] == 0) Inf else (box[["w"]] / 2 + 4) / abs(v[1]), if (v[2] == 0) Inf else (box[["h"]] / 2 + 4) / abs(v[2]))
    from + v * min(1, s)
  }
  if (!anyNA(by)) {
    at <- pmax(10, (p + q) / 2 + d / len * by[1] + n * by[2])
    # El control que hace pasar la curva por `at` depende de los bordes, y al revés.
    ctrl <- 2 * at - (p + q) / 2
    for (k in 1:12) ctrl <- (4 * at - edge(p, bp) - edge(q, bq)) / 2
  }
  rbind(edge(p, bp), ctrl, edge(q, bq))
}

# Curvatura de cada relación del mapa (0, 46, -46, 92...): las que unen los
# mismos dos códigos se separan; el signo se refiere al sentido de la pareja.
quali_map_bows <- function(l) {
  key <- paste(pmin(l$from, l$to), pmax(l$from, l$to))
  k <- stats::ave(seq_along(key), key, FUN = seq_along); n <- as.integer(table(key)[key])
  b <- (k - (n + 1) / 2) * 56
  b[n == 1] <- 26
  ifelse(l$from <= l$to, b, -b)
}

quali_map_plot <- function(q, show_parents = TRUE, scale = 1) {
  ids <- names(q$map)
  pos <- do.call(rbind, q$map); rownames(pos) <- ids
  box <- t(vapply(ids, function(i) quali_map_box(q$codes[[i]]$name), c(w = 0, h = 0)))
  l <- q$code_links
  g <- ggplot2::ggplot()
  if (show_parents) {
    kids <- ids[vapply(ids, function(i) q$codes[[i]]$parent %in% ids, TRUE)]
    if (length(kids)) {
      pa <- vapply(kids, function(i) q$codes[[i]]$parent, "")
      g <- g + ggplot2::geom_segment(ggplot2::aes(.data$x, -.data$y, xend = .data$xe, yend = -.data$ye), linetype = "dotted", colour = "#8b97a3",
                                     data = data.frame(x = pos[pa, 1], y = pos[pa, 2], xe = pos[kids, 1], ye = pos[kids, 2]))
    }
  }
  lab <- NULL; path <- NULL
  if (nrow(l)) {
    bows <- quali_map_bows(l)
    t <- seq(0, 1, length.out = 24)
    for (i in seq_len(nrow(l))) {
      z <- quali_map_curve(pos[l$from[i], ], pos[l$to[i], ], box[l$from[i], ], box[l$to[i], ], bows[i], c(l$dx[i], l$dy[i]))
      xy <- outer((1 - t)^2, z[1, ]) + outer(2 * t * (1 - t), z[2, ]) + outer(t^2, z[3, ])
      path <- rbind(path, xy)
      ty <- q$link_types[[l$type[i]]]
      g <- g + ggplot2::geom_path(ggplot2::aes(.data$x, -.data$y), data = data.frame(x = xy[, 1], y = xy[, 2]), colour = "#4b5f73", linewidth = .6,
                                  arrow = ggplot2::arrow(length = ggplot2::unit(6, "pt"), type = "closed", ends = if (ty$directed) "last" else "both"))
      lab <- rbind(lab, data.frame(x = xy[12, 1], y = xy[12, 2], lab = ty$name))
    }
  }
  nodes <- data.frame(x = pos[, 1], y = pos[, 2], w = box[, "w"], h = box[, "h"], col = vapply(ids, function(i) q$codes[[i]]$color, ""),
                      lab = quali_wrap(vapply(ids, function(i) q$codes[[i]]$name, ""), 22))
  xr <- range(nodes$x - nodes$w / 2, nodes$x + nodes$w / 2, lab$x, path[, 1]) + c(-20, 20)
  yr <- range(nodes$y - nodes$h / 2, nodes$y + nodes$h / 2, lab$y, path[, 2]) + c(-16, 16)
  # 1 unidad del mapa = 1/96 de pulgada, con un máximo de 10 pulgadas.
  k <- min(1, 10 / (diff(xr) / 96), 9 / (diff(yr) / 96))
  g <- g +
    ggplot2::geom_rect(ggplot2::aes(xmin = .data$x - .data$w / 2, xmax = .data$x + .data$w / 2, ymin = -.data$y - .data$h / 2, ymax = -.data$y + .data$h / 2),
                       data = nodes, fill = "white", colour = nodes$col, linewidth = .9) +
    ggplot2::geom_text(ggplot2::aes(.data$x, -.data$y, label = .data$lab), data = nodes, size = 3.5 * k * scale, lineheight = .95)
  if (!is.null(lab)) {
    args <- c(list(ggplot2::aes(.data$x, -.data$y, label = .data$lab), data = lab, size = 2.9 * k * scale, label.padding = ggplot2::unit(1.5, "pt"),
                   fill = "white", colour = "#34414e"), label_no_border())
    g <- g + do.call(ggplot2::geom_label, args)
  }
  g <- g + ggplot2::coord_fixed(xlim = xr, ylim = -rev(yr), expand = FALSE) + theme_apa() +
    ggplot2::theme(axis.line = ggplot2::element_blank(), axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                   axis.title = ggplot2::element_blank())
  list(plot = g, width = max(3, diff(xr) / 96 * k), height = max(1.6, diff(yr) / 96 * k))
}
