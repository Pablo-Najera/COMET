# Visualización: los gráficos --------------------------------------------------------------
#
# viz_defs() devuelve la definición de cada gráfico (véase R/viz.R): sus
# variables, sus opciones propias y la función que dibuja las figuras.

viz_defs <- function() {
  list(
    viz_hist = viz_def_hist(), viz_density = viz_def_density(), viz_box = viz_def_box("box"),
    viz_violin = viz_def_box("violin"), viz_dots = viz_def_box("dots"), viz_ridge = viz_def_ridge(),
    viz_qq = viz_def_qq(), viz_scatter = viz_def_scatter(), viz_pairs = viz_def_pairs(),
    viz_corrheat = viz_def_corrheat(), viz_density2d = viz_def_density2d(), viz_means = viz_def_means("means"),
    viz_interaction = viz_def_means("interaction"), viz_lollipop = viz_def_lollipop(), viz_profile = viz_def_profile(),
    viz_bars = viz_def_bars(), viz_mosaic = viz_def_mosaic(), viz_pie = viz_def_pie(), viz_lines = viz_def_lines("lines"),
    viz_spaghetti = viz_def_lines("spaghetti"))
}

cont_vars <- function(id = "vars", label = L2("Variables", "Variables"), multiple = TRUE)
  opt_variables(id, label, measures = c("continuous", "ordinal"), multiple = multiple)

# Distribución ------------------------------------------------------------------------------

viz_def_hist <- function() list(
  variables = list(cont_vars(), group_var()),
  plot = list(
    opt_choice("bins_method", L2("N\u00famero de intervalos", "Number of bins"),
               list(fd = L2("Autom\u00e1tico (Freedman-Diaconis)", "Automatic (Freedman-Diaconis)"), sturges = "Sturges",
                    fixed = L2("Fijo", "Fixed"))),
    opt_number("bins", L2("Intervalos", "Bins"), 20, min = 2, max = 200, step = 1),
    opt_choice("y_scale", L2("Eje Y", "Y axis"), list(count = L2("Frecuencia", "Count"), percent = L2("Porcentaje", "Percentage"),
                                                       density = L2("Densidad", "Density"))),
    opt_checkbox("curve_density", L2("Curva de densidad", "Density curve"), FALSE),
    opt_checkbox("curve_normal", L2("Curva normal", "Normal curve"), FALSE),
    opt_choice("group_mode", L2("Grupos", "Groups"), list(overlay = L2("Superpuestos", "Overlaid"), stack = L2("Apilados", "Stacked"),
                                                          facet = L2("En paneles", "In panels"))),
    opt_slider("alpha", L2("Opacidad (%)", "Opacity (%)"), 80, min = 10, max = 100, step = 5)),
  conditions = list(bins = function(v) identical(v$bins_method, "fixed"), group_mode = function(v) length(v$group) > 0),
  y0 = FALSE, xlim = TRUE,
  run = function(data, options, ctx, T, style) {
    figs <- list()
    for (v in options$vars) {
      d <- viz_frame(data, v, options$group)
      x <- d[[v]]
      if (length(x) < 2) next
      bins <- switch(options$bins_method, fixed = options$bins, sturges = grDevices::nclass.Sturges(x),
                     max(5, min(60, grDevices::nclass.FD(x))))
      bw <- diff(range(x)) / bins
      if (!is.finite(bw) || bw <= 0) bw <- 1
      grp <- length(options$group) > 0
      mode <- if (grp) options$group_mode else "none"
      alpha <- options$alpha / 100
      df <- data.frame(x = x, g = if (grp) d[[options$group]] else factor(""))
      grouped <- mode %in% c("overlay", "stack")
      mapping <- switch(options$y_scale,
        density = if (grouped) ggplot2::aes(y = ggplot2::after_stat(density), fill = .data$g) else ggplot2::aes(y = ggplot2::after_stat(density)),
        percent = if (grouped) ggplot2::aes(y = ggplot2::after_stat(count / sum(count) * 100), fill = .data$g)
                  else ggplot2::aes(y = ggplot2::after_stat(count / sum(count) * 100)),
        if (grouped) ggplot2::aes(y = ggplot2::after_stat(count), fill = .data$g) else ggplot2::aes(y = ggplot2::after_stat(count)))
      p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x))
      p <- if (grouped) {
        p + ggplot2::geom_histogram(mapping, binwidth = bw, boundary = min(x), colour = "white",
                                    linewidth = .25, alpha = alpha, position = if (mode == "stack") "stack" else "identity")
      } else {
        p + ggplot2::geom_histogram(mapping, binwidth = bw, boundary = min(x), fill = style_fill(style),
                                    colour = "white", linewidth = .25, alpha = alpha)
      }
      if (mode == "facet") p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$g))
      # Curvas en la escala del eje Y.
      ntot <- length(x)
      curve <- function(kind) {
        parts <- if (mode == "none") list(df) else split(df, df$g, drop = TRUE)
        do.call(rbind, lapply(parts, function(s) {
          if (nrow(s) < 2) return(NULL)
          xs <- seq(min(x), max(x), length.out = 200)
          dens <- if (kind == "normal") stats::dnorm(xs, mean(s$x), stats::sd(s$x)) else {
            k <- stats::density(s$x, from = min(x), to = max(x), n = 200); k$y }
          k <- switch(options$y_scale, density = 1, percent = 100 * bw * nrow(s) / ntot, bw * nrow(s))
          data.frame(x = xs, y = dens * k, g = s$g[1])
        }))
      }
      lw <- .7
      for (kind in c(if (isTRUE(options$curve_density)) "density", if (isTRUE(options$curve_normal)) "normal")) {
        cd <- curve(kind)
        if (is.null(cd)) next
        lt <- if (kind == "normal") "dashed" else "solid"
        p <- p + if (mode %in% c("overlay", "stack")) ggplot2::geom_line(data = cd, ggplot2::aes(x = .data$x, y = .data$y, colour = .data$g),
                                                                       linewidth = lw, linetype = lt)
                 else ggplot2::geom_line(data = cd, ggplot2::aes(x = .data$x, y = .data$y), colour = style_accent(style),
                                         linewidth = lw, linetype = lt)
      }
      p <- p + num_scale("x", T("es", "en")) + num_scale("y", T("es", "en"), expand = ggplot2::expansion(mult = c(0, .05)))
      note <- c(T(sprintf("%d intervalos de amplitud %s.", bins, format_number(bw, 3, T("es", "en"))),
                  sprintf("%d bins of width %s.", bins, format_number(bw, 3, "en"))),
                if (isTRUE(options$curve_normal)) T("En l\u00ednea discontinua, la curva normal con la media y la *DT* observadas.",
                                                   "Dashed line: normal curve with the observed mean and *SD*."))
      figs[[length(figs) + 1]] <- list(plot = p, x = v, y = switch(options$y_scale, density = T("Densidad", "Density"),
        percent = T("Porcentaje", "Percentage"), T("Frecuencia", "Count")), legend = if (grp) options$group,
        title = paste0(T("Histograma de ", "Histogram of "), v), suffix = v, note = note)
    }
    if (!length(figs)) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
    figs
  })

viz_def_density <- function() list(
  variables = list(cont_vars(), group_var()),
  plot = list(
    opt_slider("adjust", L2("Ancho de banda (multiplicador)", "Bandwidth (multiplier)"), 1, min = 0.1, max = 5, step = 0.1,
               left = L2("M\u00e1s detalle", "More detail"), right = L2("M\u00e1s suave", "Smoother"),
               help = L2("Multiplica el ancho de banda de Silverman: menos de 1 da curvas m\u00e1s detalladas; m\u00e1s de 1, m\u00e1s suaves.",
                         "Multiplies Silverman's bandwidth: below 1 gives more detailed curves; above 1, smoother ones.")),
    opt_checkbox("filled", L2("Rellenar el \u00e1rea", "Fill the area"), TRUE),
    opt_checkbox("rug", L2("Marcas de los casos en el eje (rug)", "Case marks on the axis (rug)"), FALSE),
    opt_checkbox("mean_line", L2("L\u00ednea de la media", "Mean line"), FALSE),
    opt_choice("group_mode", L2("Grupos", "Groups"), list(overlay = L2("Superpuestos", "Overlaid"), facet = L2("En paneles", "In panels")))),
  conditions = list(group_mode = function(v) length(v$group) > 0),
  y0 = FALSE, xlim = TRUE,
  run = function(data, options, ctx, T, style) {
    figs <- list()
    for (v in options$vars) {
      d <- viz_frame(data, v, options$group)
      if (nrow(d) < 2) next
      grp <- length(options$group) > 0
      df <- data.frame(x = d[[v]], g = if (grp) d[[options$group]] else factor(""))
      overlay <- grp && options$group_mode == "overlay"
      p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x))
      p <- if (overlay) p + ggplot2::geom_density(ggplot2::aes(colour = .data$g, fill = .data$g), adjust = options$adjust,
                                                  alpha = if (isTRUE(options$filled)) .35 else 0, linewidth = .7)
           else p + ggplot2::geom_density(adjust = options$adjust, fill = if (isTRUE(options$filled)) style_fill(style) else NA,
                                          alpha = .6, colour = "black", linewidth = .6)
      if (grp && !overlay) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$g))
      if (isTRUE(options$rug)) p <- p + ggplot2::geom_rug(alpha = .4, length = ggplot2::unit(.02, "npc"))
      if (isTRUE(options$mean_line)) {
        mm <- stats::aggregate(x ~ g, df, mean)
        p <- p + if (overlay) ggplot2::geom_vline(data = mm, ggplot2::aes(xintercept = .data$x, colour = .data$g), linetype = "dashed")
                 else ggplot2::geom_vline(data = mm, ggplot2::aes(xintercept = .data$x), colour = style_accent(style), linetype = "dashed")
      }
      p <- p + num_scale("x", T("es", "en")) + num_scale("y", T("es", "en"), expand = ggplot2::expansion(mult = c(0, .05)))
      figs[[length(figs) + 1]] <- list(plot = p, x = v, y = T("Densidad", "Density"), legend = if (grp) options$group,
        title = paste0(T("Densidad de ", "Density of "), v), suffix = v,
        note = T(sprintf("Estimaci\u00f3n de n\u00facleo gaussiano; ancho de banda de Silverman \u00d7 %s.", format_number(options$adjust, 1, "es")),
                 sprintf("Gaussian kernel estimate; Silverman's bandwidth \u00d7 %s.", format_number(options$adjust, 1, "en"))))
    }
    if (!length(figs)) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
    figs
  })

# Caja, violín y puntos (nube de lluvia) comparten estructura: varias
# variables sin grupos van juntas en un gráfico; con grupos, un gráfico por
# variable.
viz_def_box <- function(kind) {
  plot <- switch(kind,
    box = list(
      opt_checkbox("mean_point", L2("Marcar la media", "Mark the mean"), TRUE),
      opt_checkbox("notch", L2("Muescas (IC de la mediana)", "Notches (median CI)"), FALSE),
      opt_checkbox("varwidth", L2("Anchura proporcional al tama\u00f1o del grupo", "Width proportional to group size"), FALSE),
      opt_choice("points", L2("Casos", "Cases"), list(outliers = L2("Solo los at\u00edpicos", "Outliers only"),
                                                     all = L2("Todos (dispersos)", "All (jittered)"), none = L2("Ninguno", "None"))),
      opt_number("whisker", L2("Bigotes (m\u00faltiplo del rango intercuart\u00edlico)", "Whiskers (multiple of the IQR)"), 1.5, min = 0.5, max = 5, step = 0.5)),
    violin = list(
      opt_choice("inner", L2("Interior", "Inside"), list(box = L2("Diagrama de caja", "Box plot"), quartiles = L2("Cuartiles", "Quartiles"),
                                                       none = L2("Nada", "Nothing"))),
      opt_checkbox("mean_point", L2("Marcar la media", "Mark the mean"), FALSE),
      opt_checkbox("show_points", L2("Mostrar los casos", "Show the cases"), FALSE),
      opt_checkbox("trim", L2("Recortar en los valores extremos", "Trim at the extreme values"), TRUE),
      opt_slider("adjust", L2("Ancho de banda (multiplicador)", "Bandwidth (multiplier)"), 1, min = 0.1, max = 5, step = 0.1,
                 left = L2("M\u00e1s detalle", "More detail"), right = L2("M\u00e1s suave", "Smoother"))),
    dots = list(
      opt_choice("dots_style", L2("Tipo", "Type"), list(raincloud = L2("Nube de lluvia (densidad, caja y casos)", "Raincloud (density, box and cases)"),
                                                     strip = L2("Puntos dispersos", "Jittered points"),
                                                     dotplot = L2("Puntos apilados", "Stacked dots"))),
      opt_checkbox("mean_point", L2("Marcar la media", "Mark the mean"), TRUE),
      opt_slider("jitter", L2("Dispersi\u00f3n horizontal (%)", "Horizontal jitter (%)"), 40, min = 0, max = 100, step = 5),
      opt_slider("alpha", L2("Opacidad de los puntos (%)", "Point opacity (%)"), 60, min = 10, max = 100, step = 5)))
  list(
    variables = list(cont_vars(), opt_var1("group", L2("Grupos (eje X)", "Groups (X axis)"), c("nominal", "ordinal"), required = FALSE),
                     opt_var1("fill_by", L2("Subgrupos (color)", "Subgroups (color)"), c("nominal", "ordinal"), required = FALSE)),
    plot = plot,
    conditions = c(list(fill_by = function(v) length(v$group) > 0),
                   if (kind == "dots") list(jitter = function(v) !identical(v$dots_style, "dotplot"))),
    flip = TRUE, y0 = TRUE,
    run = function(data, options, ctx, T, style) {
      vars <- options$vars
      grp <- length(options$group) > 0
      sub <- grp && length(options$fill_by) > 0
      lang <- T("es", "en")
      build <- function(df, xlab, ylab, suffix) {
        p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y))
        fill_aes <- if (sub) ggplot2::aes(fill = .data$f) else NULL
        dodge <- ggplot2::position_dodge(width = .8)
        single_fill <- if (sub) NULL else style_fill(style)
        add <- function(layer) p <<- p + layer
        if (kind == "box") {
          out_shape <- if (options$points == "outliers") 21 else NA
          args <- list(mapping = fill_aes, width = if (sub) .7 else .55, notch = isTRUE(options$notch), varwidth = isTRUE(options$varwidth),
                       coef = options$whisker, outlier.shape = out_shape, outlier.fill = "white", colour = "black", linewidth = .4)
          if (!sub) args$fill <- single_fill else args$position <- dodge
          add(do.call(ggplot2::geom_boxplot, args))
          if (options$points == "all") add(if (sub) ggplot2::geom_point(ggplot2::aes(fill = .data$f), shape = 21, colour = "grey20", alpha = .5, size = 1,
                                                                         position = ggplot2::position_jitterdodge(jitter.width = .15, dodge.width = .8), show.legend = FALSE)
                                           else ggplot2::geom_point(alpha = .45, size = 1, position = ggplot2::position_jitter(width = .12, height = 0)))
        } else if (kind == "violin") {
          # La densidad necesita al menos dos casos en algún grupo (si no,
          # ggplot2 deja el gráfico vacío con un aviso).
          cnt <- table(if (sub) interaction(df$x, df$f, drop = TRUE) else df$x)
          if (!length(cnt) || all(cnt < 2)) viz_stop(T("No hay datos suficientes (al menos dos casos por grupo).",
                                                        "There are not enough data (at least two cases per group)."))
          args <- list(mapping = fill_aes, trim = isTRUE(options$trim), adjust = options$adjust, colour = "black", linewidth = .4,
                       scale = "width", width = .8)
          # Cuartiles: draw_quantiles hasta ggplot2 3.5; quantile.linetype desde la 4.0.
          if (options$inner == "quartiles") {
            if (utils::packageVersion("ggplot2") >= "4.0.0") args$quantile.linetype <- 1 else args$draw_quantiles <- c(.25, .5, .75)
          }
          if (!sub) args$fill <- single_fill else args$position <- dodge
          add(do.call(ggplot2::geom_violin, args))
          if (options$inner == "box") add(ggplot2::geom_boxplot(if (sub) ggplot2::aes(group = interaction(.data$x, .data$f)) else NULL,
            width = .12, fill = "white", outlier.shape = NA, colour = "black", linewidth = .35, position = if (sub) dodge else "identity"))
          if (isTRUE(options$show_points)) add(if (sub) ggplot2::geom_point(ggplot2::aes(fill = .data$f), shape = 21, colour = "grey20", alpha = .5, size = .9,
                                                                             position = ggplot2::position_jitterdodge(jitter.width = .1, dodge.width = .8), show.legend = FALSE)
                                               else ggplot2::geom_point(alpha = .4, size = .9, position = ggplot2::position_jitter(width = .08, height = 0)))
        } else {
          a <- options$alpha / 100; jw <- options$jitter / 100 * .4
          if (options$dots_style == "raincloud") {
            # Eje X numérico: media nube (densidad) a la derecha, caja estrecha en el centro y casos a la izquierda.
            k <- if (sub) nlevels(df$f) else 1
            off <- if (sub) (as.numeric(df$f) - (k + 1) / 2) * .8 / k else 0
            df$pos <- as.numeric(df$x) + off
            df$id <- interaction(df$x, if (sub) df$f else 1, drop = TRUE)
            set.seed(1)
            df$jx <- df$pos - .14 / k - stats::runif(nrow(df), 0, jw / k)
            dens <- do.call(rbind, lapply(split(df, df$id, drop = TRUE), function(s) {
              if (nrow(s) < 2 || stats::sd(s$y) == 0) return(NULL)
              kd <- stats::density(s$y, n = 128)
              h <- kd$y / max(kd$y) * .38 / k
              data.frame(px = c(s$pos[1], s$pos[1] + h, s$pos[1]), py = c(min(kd$x), kd$x, max(kd$x)), grp = s$id[1], f = if (sub) s$f[1] else NA)
            }))
            p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$pos, y = .data$y))
            if (!is.null(dens)) {
              if (sub) add(ggplot2::geom_polygon(data = dens, ggplot2::aes(x = .data$px, y = .data$py, group = .data$grp, fill = .data$f),
                                                  colour = NA, alpha = .7))
              else add(ggplot2::geom_polygon(data = dens, ggplot2::aes(x = .data$px, y = .data$py, group = .data$grp),
                                             fill = single_fill, colour = NA, alpha = .8))
            }
            add(ggplot2::geom_boxplot(ggplot2::aes(group = .data$id), width = .08 / k, outlier.shape = NA, fill = "white", colour = "black", linewidth = .35))
            add(if (sub) ggplot2::geom_point(ggplot2::aes(x = .data$jx, fill = .data$f), shape = 21, colour = "grey20", alpha = a, size = 1, show.legend = FALSE)
                else ggplot2::geom_point(ggplot2::aes(x = .data$jx), alpha = a, size = 1))
            add(ggplot2::scale_x_continuous(breaks = seq_len(nlevels(df$x)), labels = levels(df$x)))
          } else if (options$dots_style == "strip") {
            if (sub) add(ggplot2::geom_point(ggplot2::aes(colour = .data$f), alpha = a, size = 1.6,
                                             position = ggplot2::position_jitterdodge(jitter.width = jw, dodge.width = .8)))
            else add(ggplot2::geom_point(alpha = a, size = 1.6, shape = 21, colour = "black", fill = single_fill,
                                         position = ggplot2::position_jitter(width = jw, height = 0)))
          } else {
            # Con subgrupos, el relleno lo da la paleta: no se fija ningún color (fill = NULL lo anularía).
            args <- list(mapping = fill_aes, binaxis = "y", stackdir = "center", dotsize = .6, colour = "black",
                         position = if (sub) dodge else "identity", binwidth = diff(range(df$y)) / 40)
            if (!sub) args$fill <- single_fill
            add(do.call(ggplot2::geom_dotplot, args))
          }
        }
        if (isTRUE(options$mean_point)) {
          rain <- kind == "dots" && options$dots_style == "raincloud"
          add(ggplot2::stat_summary(if (rain) ggplot2::aes(group = .data$id) else if (sub) ggplot2::aes(group = .data$f) else NULL,
                                    fun = mean, geom = "point", shape = 23, size = 2.6, fill = "white", colour = "black",
                                    position = if (sub && !rain) dodge else "identity"))
        }
        if (!grp && length(vars) == 1) p <- p + ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
        p <- p + num_scale("y", lang)
        list(plot = p, x = xlab, y = ylab, legend = if (sub) options$fill_by, suffix = suffix, flip_ok = TRUE,
             note = c(if (isTRUE(options$mean_point)) T("El rombo blanco marca la media.", "The white diamond marks the mean."),
                      if (kind == "box") T(sprintf("Bigotes hasta %s veces el rango intercuart\u00edlico.", format_number(options$whisker, 1, lang)),
                                           sprintf("Whiskers up to %s times the interquartile range.", format_number(options$whisker, 1, lang)))))
      }
      ttl <- switch(kind, box = T("Diagrama de caja", "Box plot"), violin = T("Gr\u00e1fico de viol\u00edn", "Violin plot"),
                    dots = T("Gr\u00e1fico de puntos", "Dot plot"))
      figs <- list()
      if (!grp) {
        d <- data[vars]
        long <- do.call(rbind, lapply(vars, function(v) {
          y <- d[[v]][!is.na(d[[v]])]
          data.frame(x = rep(v, length(y)), y = y)
        }))
        if (is.null(long) || !nrow(long)) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
        long$x <- factor(long$x, levels = vars)
        f <- build(long, if (length(vars) == 1) NULL else T("Variable", "Variable"),
                   if (length(vars) == 1) vars else T("Valor", "Value"), NULL)
        f$title <- paste0(ttl, if (length(vars) == 1) paste0(T(" de ", " of "), vars))
        figs[[1]] <- f
      } else {
        for (v in vars) {
          d <- viz_frame(data, v, c(options$group, if (sub) options$fill_by))
          if (!nrow(d)) next
          df <- data.frame(x = d[[options$group]], y = d[[v]], f = if (sub) d[[options$fill_by]] else NA)
          f <- build(df, options$group, v, v)
          f$title <- paste0(ttl, T(" de ", " of "), v)
          figs[[length(figs) + 1]] <- f
        }
      }
      figs
    })
}

viz_def_ridge <- function() list(
  variables = list(cont_vars("var", L2("Variable", "Variable"), multiple = FALSE),
                   group_var("group", L2("Grupos (una cresta por grupo)", "Groups (one ridge per group)"), required = TRUE)),
  plot = list(
    opt_number("overlap", L2("Solapamiento", "Overlap"), 1.6, min = 0.5, max = 4, step = 0.1,
               help = L2("Altura de cada cresta respecto a la separaci\u00f3n entre grupos: m\u00e1s de 1, las crestas se solapan.",
                         "Height of each ridge relative to the spacing between groups: above 1, ridges overlap.")),
    opt_slider("adjust", L2("Ancho de banda (multiplicador)", "Bandwidth (multiplier)"), 1, min = 0.1, max = 5, step = 0.1,
                 left = L2("M\u00e1s detalle", "More detail"), right = L2("M\u00e1s suave", "Smoother")),
    opt_checkbox("by_group", L2("Un color por grupo", "One color per group"), TRUE),
    opt_checkbox("median_line", L2("Marcar la mediana", "Mark the median"), TRUE)),
  y0 = FALSE, xlim = TRUE, ylim = FALSE, height = 12,
  run = function(data, options, ctx, T, style) {
    v <- options$var
    d <- viz_frame(data, v, options$group)
    g <- d[[options$group]]
    lv <- levels(g)
    rng <- range(d[[v]])
    parts <- lapply(seq_along(lv), function(i) {
      y <- d[[v]][g == lv[i]]
      if (length(y) < 2 || stats::sd(y) == 0) return(NULL)
      k <- stats::density(y, adjust = options$adjust, n = 256, from = rng[1] - diff(rng) * .05, to = rng[2] + diff(rng) * .05)
      data.frame(x = k$x, h = k$y, g = lv[i], base = i, med = stats::median(y))
    })
    df <- do.call(rbind, parts)
    if (is.null(df)) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
    df$top <- df$base + df$h / max(df$h) * options$overlap
    df$g <- factor(df$g, levels = lv)
    p <- ggplot2::ggplot(df)
    # Se dibujan de atrás hacia delante.
    for (i in rev(seq_along(lv))) {
      s <- df[df$g == lv[i], ]
      if (!nrow(s)) next
      p <- p + if (isTRUE(options$by_group)) ggplot2::geom_ribbon(data = s, ggplot2::aes(x = .data$x, ymin = .data$base, ymax = .data$top, fill = .data$g),
                                                                  colour = "black", linewidth = .3, alpha = .85)
               else ggplot2::geom_ribbon(data = s, ggplot2::aes(x = .data$x, ymin = .data$base, ymax = .data$top),
                                         fill = style_fill(style), colour = "black", linewidth = .3, alpha = .85)
      if (isTRUE(options$median_line)) {
        hm <- stats::approx(s$x, s$top, s$med[1])$y
        p <- p + ggplot2::annotate("segment", x = s$med[1], xend = s$med[1], y = s$base[1], yend = hm, colour = "black", linewidth = .5)
      }
    }
    p <- p + ggplot2::scale_y_continuous(breaks = seq_along(lv), labels = lv, expand = ggplot2::expansion(mult = c(.02, .1))) +
      num_scale("x", T("es", "en")) + ggplot2::guides(fill = "none")
    list(list(plot = p, x = v, y = options$group, title = paste0(T("Crestas de ", "Ridgeline of "), v, T(" por ", " by "), options$group),
              note = c(T("Densidades de n\u00facleo de cada grupo, a escala com\u00fan.", "Kernel densities of each group, on a common scale."),
                       if (isTRUE(options$median_line)) T("La l\u00ednea vertical marca la mediana.", "The vertical line marks the median."))))
  })

viz_def_qq <- function() list(
  variables = list(cont_vars(), group_var("group", L2("Paneles por grupo", "Panels by group"))),
  plot = list(
    opt_checkbox("band", L2("Banda de confianza", "Confidence band"), TRUE),
    opt_checkbox("detrended", L2("Sin tendencia (desviaciones de la recta)", "Detrended (deviations from the line)"), FALSE),
    opt_choice("band_type", L2("Tipo de banda", "Band type"),
               list(pointwise = L2("Puntual", "Pointwise"), simultaneous = L2("Simult\u00e1nea (sensible a las colas)", "Simultaneous (tail-sensitive)")),
               help = L2(paste("La puntual cubre cada punto por separado: con muchos puntos, es esperable que alguno quede fuera aunque los",
                               "datos sean normales. La simult\u00e1nea (Aldor-Noiman et al., 2013) cubre todos a la vez."),
                         paste("The pointwise band covers each point separately: with many points, some are expected to fall outside even",
                               "if the data are normal. The simultaneous band (Aldor-Noiman et al., 2013) covers all of them at once."))),
    level_option("band_level")),
  conditions = list(band_level = function(v) isTRUE(v$band), band_type = function(v) isTRUE(v$band)),
  y0 = FALSE, xlim = TRUE,
  run = function(data, options, ctx, T, style) {
    figs <- list()
    lev <- options$band_level / 100
    simult <- identical(options$band_type, "simultaneous")
    for (v in options$vars) {
      d <- viz_frame(data, v, options$group)
      grp <- length(options$group) > 0
      g <- if (grp) d[[options$group]] else factor(rep("", nrow(d)))
      parts <- lapply(split(d[[v]], g, drop = TRUE), function(y) {
        n <- length(y); if (n < 3) return(NULL)
        y <- sort(y); pp <- stats::ppoints(n); q <- stats::qnorm(pp)
        # Recta por los cuartiles (como stat_qq_line) y banda puntual por los estadísticos de orden.
        qy <- stats::quantile(y, c(.25, .75), type = 7); qx <- stats::qnorm(c(.25, .75))
        b <- diff(qy) / diff(qx); a <- qy[1] - b * qx[1]
        i <- seq_len(n)
        g <- if (simult) ts_band_level(n, lev) else 1 - lev
        lo <- a + b * stats::qnorm(stats::qbeta(g / 2, i, n - i + 1))
        hi <- a + b * stats::qnorm(stats::qbeta(1 - g / 2, i, n - i + 1))
        fit <- a + b * q
        if (isTRUE(options$detrended)) { y <- y - fit; lo <- lo - fit; hi <- hi - fit; fit <- 0 * fit }
        data.frame(q = q, y = y, fit = fit, lo = lo, hi = hi)
      })
      ok <- !vapply(parts, is.null, TRUE)
      if (!any(ok)) next
      df <- do.call(rbind, Map(function(s, nm) cbind(s, g = nm), parts[ok], names(parts)[ok]))
      df$g <- factor(df$g, levels = names(parts)[ok])
      p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$q))
      if (isTRUE(options$band)) p <- p + ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$lo, ymax = .data$hi), fill = style_fill(style), alpha = .3)
      p <- p + ggplot2::geom_line(ggplot2::aes(y = .data$fit), colour = style_accent(style), linewidth = .7) +
        ggplot2::geom_point(ggplot2::aes(y = .data$y), shape = 21, fill = "white", colour = "black", size = 1.6) +
        num_scale("y", T("es", "en"))
      if (grp) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$g))
      figs[[length(figs) + 1]] <- list(plot = p, x = T("Cuantiles te\u00f3ricos (normal)", "Theoretical quantiles (normal)"),
        y = if (isTRUE(options$detrended)) T("Desviaci\u00f3n de la recta", "Deviation from the line") else v,
        title = paste0(T("Gr\u00e1fico Q-Q de ", "Q-Q plot of "), v), suffix = v,
        note = c(T("Recta por los cuartiles.", "Line through the quartiles."),
                 if (isTRUE(options$band) && !simult) T(sprintf("Banda de confianza puntual del %s %% (estad\u00edsticos de orden).", level_text(options$band_level, "es")),
                                                        sprintf("%s%% pointwise confidence band (order statistics).", level_text(options$band_level, "en"))),
                 if (isTRUE(options$band) && simult) T(sprintf("Banda de confianza simult\u00e1nea del %s %%, sensible a las colas (Aldor-Noiman et al., 2013).",
                                                               level_text(options$band_level, "es")),
                                                       sprintf("%s%% simultaneous tail-sensitive confidence band (Aldor-Noiman et al., 2013).",
                                                               level_text(options$band_level, "en")))))
    }
    if (!length(figs)) viz_stop(T("No hay datos suficientes (al menos tres casos).", "There are not enough data (at least three cases)."))
    figs
  })

# Relación ----------------------------------------------------------------------------------

viz_def_scatter <- function() list(
  variables = list(cont_vars("x", L2("Eje X", "X axis"), multiple = FALSE), cont_vars("y", L2("Eje Y", "Y axis"), multiple = FALSE),
                   group_var(), opt_var1("panel", L2("Paneles", "Panels"), c("nominal", "ordinal"), required = FALSE)),
  plot = list(
    opt_choice("fit", L2("L\u00ednea de ajuste", "Fit line"), list(lm = L2("Recta de regresi\u00f3n", "Regression line"),
                                                                  loess = L2("Curva suavizada (loess)", "Smoothed curve (loess)"),
                                                                  none = L2("Ninguna", "None"))),
    opt_checkbox("fit_by_group", L2("Una l\u00ednea por grupo", "One line per group"), TRUE),
    opt_checkbox("fit_se", L2("Banda de confianza de la l\u00ednea", "Confidence band of the line"), TRUE),
    opt_checkbox("show_r", L2("Correlaci\u00f3n en la nota", "Correlation in the note"), TRUE),
    opt_slider("jitter", L2("Dispersi\u00f3n de los puntos (%)", "Point jitter (%)"), 0, min = 0, max = 100, step = 5,
               help = L2("\u00datil con variables con pocos valores (p. ej., \u00edtems Likert), para que no se oculten los puntos repetidos.",
                         "Useful with variables with few values (e.g., Likert items), so that repeated points are not hidden.")),
    opt_slider("alpha", L2("Opacidad de los puntos (%)", "Point opacity (%)"), 80, min = 10, max = 100, step = 5),
    opt_number("size", L2("Tama\u00f1o de los puntos", "Point size"), 1.8, min = 0.5, max = 6, step = 0.1)),
  conditions = list(fit_by_group = function(v) length(v$group) > 0 && !identical(v$fit, "none"),
                    fit_se = function(v) !identical(v$fit, "none")),
  y0 = FALSE, xlim = TRUE,
  run = function(data, options, ctx, T, style) {
    d <- viz_frame(data, c(options$x, options$y), c(options$group, options$panel))
    if (nrow(d) < 3) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
    grp <- length(options$group) > 0
    df <- data.frame(x = d[[options$x]], y = d[[options$y]], g = if (grp) d[[options$group]] else NA,
                     pn = if (length(options$panel)) d[[options$panel]] else NA)
    rx <- diff(range(df$x)); ry <- diff(range(df$y))
    pos <- if (options$jitter > 0) ggplot2::position_jitter(width = rx / 60 * options$jitter / 50, height = ry / 60 * options$jitter / 50, seed = 1) else "identity"
    a <- options$alpha / 100
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y))
    p <- p + if (grp) ggplot2::geom_point(ggplot2::aes(colour = .data$g), alpha = a, size = options$size, position = pos)
             else ggplot2::geom_point(colour = "black", fill = style_fill(style), shape = 21, alpha = a, size = options$size, position = pos)
    if (options$fit != "none") {
      method <- if (options$fit == "lm") "lm" else "loess"
      if (grp && isTRUE(options$fit_by_group)) p <- p + ggplot2::geom_smooth(ggplot2::aes(colour = .data$g, fill = .data$g), method = method,
        formula = y ~ x, se = isTRUE(options$fit_se), linewidth = .8, alpha = .2)
      else p <- p + ggplot2::geom_smooth(method = method, formula = y ~ x, se = isTRUE(options$fit_se), colour = style_accent(style),
                                         fill = style_accent(style), linewidth = .8, alpha = .2)
    }
    if (length(options$panel)) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$pn))
    p <- p + num_scale("x", T("es", "en")) + num_scale("y", T("es", "en")) + ggplot2::guides(fill = "none")
    note <- NULL
    if (isTRUE(options$show_r)) {
      ct <- cor_test_safe(df$x, df$y)
      lang <- T("es", "en")
      note <- if (is.na(ct$p.value)) T("*r* no se puede calcular (menos de tres casos o una variable constante).",
                                       "*r* cannot be computed (fewer than three cases or a constant variable).")
        else paste0("*r* = ", format_number(ct$estimate, 2, lang, leading_zero = FALSE), ", *p* ", p_text(ct$p.value, ctx$settings),
                    ", *n* = ", nrow(df), T(" (Pearson, todos los casos).", " (Pearson, all cases)."))
    }
    note <- c(note, if (options$fit == "loess") T("Curva loess (regresi\u00f3n local).", "Loess curve (local regression)."),
              if (options$jitter > 0) T("Puntos ligeramente desplazados al azar para que no se solapen.", "Points slightly jittered at random to avoid overlap."))
    list(list(plot = p, x = options$x, y = options$y, legend = if (grp) options$group,
              title = paste0(T("Dispersi\u00f3n de ", "Scatter plot of "), options$y, T(" y ", " and "), options$x), note = note))
  })

viz_def_pairs <- function() list(
  variables = list(cont_vars(), group_var()),
  plot = list(
    opt_choice("diag", L2("Diagonal", "Diagonal"), list(density = L2("Densidad", "Density"), hist = L2("Histograma", "Histogram"),
                                                      none = L2("Nada", "Nothing"))),
    opt_choice("upper", L2("Encima de la diagonal", "Above the diagonal"), list(cor = L2("Correlaci\u00f3n de Pearson", "Pearson correlation"),
                                                                               scatter = L2("Dispersi\u00f3n", "Scatter"), none = L2("Nada", "Nothing"))),
    opt_checkbox("fit", L2("Recta de regresi\u00f3n", "Regression line"), TRUE),
    opt_slider("alpha", L2("Opacidad de los puntos (%)", "Point opacity (%)"), 70, min = 10, max = 100, step = 5)),
  y0 = FALSE, xlim = FALSE, ylim = FALSE, height = 16,
  run = function(data, options, ctx, T, style) {
    vars <- options$vars
    if (length(vars) < 2) viz_stop(T("Elige al menos dos variables.", "Choose at least two variables."))
    d <- viz_frame(data, vars, options$group)
    grp <- length(options$group) > 0
    k <- length(vars); lang <- T("es", "en")
    rng <- lapply(vars, function(v) range(d[[v]]))
    names(rng) <- vars
    pts <- list(); dg <- list(); tx <- list()
    for (i in seq_len(k)) for (j in seq_len(k)) {
      xv <- vars[j]; yv <- vars[i]
      if (i == j) {
        if (options$diag == "none") next
        x <- d[[xv]]; r <- rng[[xv]]
        if (options$diag == "density" && stats::sd(x) > 0) {
          kd <- stats::density(x, n = 128)
          h <- (kd$y / max(kd$y)) * diff(r) * .9 + r[1]
          dg[[length(dg) + 1]] <- data.frame(x = kd$x, y = h, xv = xv, yv = yv, kind = "line")
        } else if (options$diag == "hist") {
          hb <- graphics::hist(x, breaks = "FD", plot = FALSE)
          hh <- hb$counts / max(hb$counts) * diff(r) * .9 + r[1]
          dg[[length(dg) + 1]] <- data.frame(xmin = utils::head(hb$breaks, -1), xmax = hb$breaks[-1], ymin = r[1], ymax = hh,
                                             xv = xv, yv = yv, kind = "rect")
        }
      } else if (i > j || options$upper == "scatter") {
        pts[[length(pts) + 1]] <- data.frame(x = d[[xv]], y = d[[yv]], g = if (grp) d[[options$group]] else NA, xv = xv, yv = yv)
      } else if (options$upper == "cor") {
        r <- stats::cor(d[[xv]], d[[yv]])
        tx[[length(tx) + 1]] <- data.frame(x = mean(rng[[xv]]), y = mean(rng[[yv]]), xv = xv, yv = yv,
                                           label = format_number(r, 2, lang, leading_zero = FALSE), size = 3 + 4 * abs(r))
      }
    }
    lv <- function(df) { df$xv <- factor(df$xv, levels = vars); df$yv <- factor(df$yv, levels = vars); df }
    p <- ggplot2::ggplot()
    if (length(pts)) {
      P <- lv(do.call(rbind, pts))
      p <- p + if (grp) ggplot2::geom_point(data = P, ggplot2::aes(.data$x, .data$y, colour = .data$g), size = 1, alpha = options$alpha / 100)
               else ggplot2::geom_point(data = P, ggplot2::aes(.data$x, .data$y), shape = 21, fill = style_fill(style), colour = "black",
                                        size = 1.1, alpha = options$alpha / 100)
      if (isTRUE(options$fit)) p <- p + ggplot2::geom_smooth(data = P, ggplot2::aes(.data$x, .data$y), method = "lm", formula = y ~ x,
                                                             se = FALSE, colour = style_accent(style), linewidth = .6)
    }
    if (length(dg)) {
      D <- lv(do.call(rbind, lapply(dg, function(x) { for (c in c("x", "y", "xmin", "xmax", "ymin", "ymax")) if (is.null(x[[c]])) x[[c]] <- NA; x })))
      if (any(D$kind == "line")) p <- p + ggplot2::geom_line(data = D[D$kind == "line", ], ggplot2::aes(.data$x, .data$y), colour = "black", linewidth = .6)
      if (any(D$kind == "rect")) p <- p + ggplot2::geom_rect(data = D[D$kind == "rect", ], ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax,
        ymin = .data$ymin, ymax = .data$ymax), fill = style_fill(style), colour = "white", linewidth = .2)
    }
    if (length(tx)) p <- p + ggplot2::geom_text(data = lv(do.call(rbind, tx)), ggplot2::aes(.data$x, .data$y, label = .data$label, size = .data$size),
                                                family = plot_family(style$font)) + ggplot2::scale_size_identity()
    # Paneles vacíos para fijar los rangos de cada variable.
    blank <- lv(do.call(rbind, lapply(seq_len(k), function(i) data.frame(x = rng[[vars[i]]], y = rng[[vars[i]]], xv = vars[i], yv = vars[i]))))
    p <- p + ggplot2::geom_blank(data = blank, ggplot2::aes(.data$x, .data$y)) +
      ggplot2::facet_grid(ggplot2::vars(.data$yv), ggplot2::vars(.data$xv), scales = "free", switch = "both") +
      num_scale("x", lang) + num_scale("y", lang) +
      ggplot2::theme(strip.placement = "outside", strip.background = ggplot2::element_blank())
    size_cm <- min(30, 5 + 3.2 * k)
    list(list(plot = p, x = NULL, y = NULL, legend = if (grp) options$group, title = T("Matriz de dispersi\u00f3n", "Scatter plot matrix"),
              aspect = 1, note = c(if (options$upper == "cor") T("Encima de la diagonal, la correlaci\u00f3n de Pearson (casos completos).",
                                                                 "Above the diagonal, the Pearson correlation (complete cases)."),
                                   T(sprintf("*n* = %d casos completos.", nrow(d)), sprintf("*n* = %d complete cases.", nrow(d))))))
  })

viz_def_corrheat <- function() list(
  variables = list(cont_vars()),
  plot = list(
    opt_choice("method", L2("Coeficiente", "Coefficient"), list(pearson = "Pearson", spearman = "Spearman", kendall = L2("Tau-b de Kendall", "Kendall's tau-b"))),
    opt_choice("triangle", L2("Mostrar", "Show"), list(lower = L2("Tri\u00e1ngulo inferior", "Lower triangle"), full = L2("Matriz completa", "Full matrix"))),
    opt_choice("order", L2("Orden de las variables", "Variable order"), list(original = L2("El elegido", "As chosen"),
                                                                            cluster = L2("Agrupadas por similitud (conglomerados)", "Grouped by similarity (clustering)"))),
    opt_checkbox("values", L2("Mostrar los valores", "Show the values"), TRUE),
    opt_checkbox("stars", L2("Marcar las significativas (*)", "Flag significant ones (*)"), FALSE),
    opt_choice("colours", L2("Colores", "Colors"), list(bluered = L2("Azul, blanco y rojo", "Blue, white and red"),
                                                      purplegreen = L2("Morado, blanco y verde", "Purple, white and green"),
                                                      browngreen = L2("Marr\u00f3n, blanco y verde azulado", "Brown, white and teal"),
                                                      grey = L2("Grises (valor absoluto)", "Grays (absolute value)")))),
  y0 = FALSE, xlim = FALSE, ylim = FALSE, height = 14,
  run = function(data, options, ctx, T, style) {
    vars <- options$vars
    if (length(vars) < 2) viz_stop(T("Elige al menos dos variables.", "Choose at least two variables."))
    lang <- T("es", "en")
    X <- data[vars]
    R <- suppressWarnings(stats::cor(X, use = "pairwise.complete.obs", method = options$method))
    ord <- if (options$order == "cluster" && length(vars) > 2) {
      D <- 1 - abs(R); D[is.na(D)] <- 1  # sin correlación calculable: distancia máxima
      stats::hclust(stats::as.dist(D))$order
    } else seq_along(vars)
    vo <- vars[ord]
    R <- R[vo, vo]
    df <- expand.grid(i = seq_along(vo), j = seq_along(vo))
    df$r <- R[cbind(df$i, df$j)]
    df$x <- factor(vo[df$j], levels = vo); df$y <- factor(vo[df$i], levels = rev(vo))
    if (options$triangle == "lower") df <- df[df$i >= df$j, ]
    df$diag <- df$i == df$j
    df$label <- ifelse(df$diag, "", format_number(df$r, 2, lang, leading_zero = FALSE))
    if (isTRUE(options$stars)) {
      pv <- vapply(seq_len(nrow(df)), function(k) if (df$diag[k]) NA_real_ else
        cor_test_safe(X[[vo[df$i[k]]]], X[[vo[df$j[k]]]], method = options$method, exact = FALSE)$p.value, 0)
      df$label <- paste0(df$label, ifelse(is.na(pv), "", ifelse(pv < .001, "***", ifelse(pv < .01, "**", ifelse(pv < .05, "*", "")))))
    }
    df$r[df$diag] <- NA
    cols <- switch(options$colours, bluered = c("#2166ac", "white", "#b2182b"), purplegreen = c("#762a83", "white", "#1b7837"),
                   browngreen = c("#8c510a", "white", "#01665e"), grey = NULL)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_tile(ggplot2::aes(fill = if (is.null(cols)) abs(.data$r) else .data$r), colour = "white", linewidth = .6)
    p <- p + if (is.null(cols)) ggplot2::scale_fill_gradient(low = "white", high = "#252525", limits = c(0, 1), na.value = "grey95", name = "|r|")
             else ggplot2::scale_fill_gradient2(low = cols[1], mid = cols[2], high = cols[3], midpoint = 0, limits = c(-1, 1), na.value = "grey95",
                                                name = c(pearson = "r", spearman = "rs", kendall = "\u03c4b")[[options$method]])
    if (isTRUE(options$values)) p <- p + ggplot2::geom_text(ggplot2::aes(label = .data$label), size = style$size / 3.2, family = plot_family(style$font))
    p <- p + ggplot2::scale_x_discrete(position = "top") + ggplot2::coord_fixed()
    list(list(plot = p, x = NULL, y = NULL, own_coord = TRUE, aspect = 1, title = T("Mapa de calor de correlaciones", "Correlation heatmap"),
              theme = ggplot2::theme(axis.line = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(), legend.position = "right",
                                     axis.text.x = ggplot2::element_text(angle = 45, hjust = 0), panel.grid = ggplot2::element_blank()),
              note = c(T("Casos excluidos pareja a pareja.", "Cases excluded pair by pair."),
                       if (options$order == "cluster") T("Variables ordenadas por conglomerado jer\u00e1rquico (distancia 1 \u2212 |*r*|).",
                                                         "Variables ordered by hierarchical clustering (distance 1 \u2212 |*r*|)."),
                       if (isTRUE(options$stars)) stars_note(lang))))
  })

viz_def_density2d <- function() list(
  variables = list(cont_vars("x", L2("Eje X", "X axis"), multiple = FALSE), cont_vars("y", L2("Eje Y", "Y axis"), multiple = FALSE)),
  plot = list(
    opt_choice("type", L2("Tipo", "Type"), list(bins = L2("Rejilla de recuentos", "Count grid"), filled = L2("Densidad rellena", "Filled density"),
                                               contours = L2("Curvas de nivel", "Contour lines"))),
    opt_number("bins", L2("Celdas por eje", "Cells per axis"), 30, min = 5, max = 100, step = 1),
    opt_checkbox("points", L2("Mostrar los puntos", "Show the points"), FALSE)),
  conditions = list(bins = function(v) identical(v$type, "bins")),
  y0 = FALSE, xlim = TRUE,
  run = function(data, options, ctx, T, style) {
    d <- viz_frame(data, c(options$x, options$y))
    if (nrow(d) < 5) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
    df <- data.frame(x = d[[options$x]], y = d[[options$y]])
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y))
    if (isTRUE(options$points)) p <- p + ggplot2::geom_point(size = .6, alpha = .35)
    hi <- if (style$palette %in% c("grey")) "#1a1a1a" else "#08306b"
    # Ancho de banda de MASS::kde2d; si la mitad central de los datos coincide, con la DT.
    h <- vapply(df, function(z) { b <- MASS::bandwidth.nrd(z); if (b > 0) b else 4 * 1.06 * stats::sd(z) * length(z)^(-1 / 5) }, 0)
    if (options$type != "bins" && any(h <= 0)) viz_stop(T("Alguna de las dos variables no var\u00eda.", "One of the two variables does not vary."))
    p <- p + switch(options$type,
      bins = list(ggplot2::geom_bin_2d(bins = options$bins), ggplot2::scale_fill_gradient(low = "#deebf7", high = hi, name = T("Casos", "Cases"))),
      filled = list(ggplot2::geom_density_2d_filled(alpha = .85, h = unname(h)), ggplot2::scale_fill_manual(values = grDevices::colorRampPalette(c("#f7fbff", hi))(30),
                                                                                             guide = "none")),
      contours = ggplot2::geom_density_2d(colour = style_accent(style), linewidth = .5, h = unname(h)))
    p <- p + num_scale("x", T("es", "en")) + num_scale("y", T("es", "en"))
    list(list(plot = p, x = options$x, y = options$y, title = paste0(T("Densidad 2D de ", "2D density of "), options$y, T(" y ", " and "), options$x),
              theme = ggplot2::theme(legend.position = "right"),
              note = if (options$type != "bins") T("Densidad de n\u00facleo bivariante.", "Bivariate kernel density.")))
  })

# Comparación -------------------------------------------------------------------------------

viz_def_means <- function(kind) {
  vars <- if (kind == "means") list(
      cont_vars("vars", L2("Variables dependientes", "Dependent variables")),
      opt_var1("x", L2("Factor (eje X)", "Factor (X axis)"), c("nominal", "ordinal"), required = FALSE),
      opt_var1("group", L2("Segundo factor (color)", "Second factor (color)"), c("nominal", "ordinal"), required = FALSE),
      opt_var1("panel", L2("Paneles", "Panels"), c("nominal", "ordinal"), required = FALSE))
    else list(
      cont_vars("vars", L2("Variable dependiente", "Dependent variable"), multiple = FALSE),
      opt_var1("x", L2("Factor (eje X)", "Factor (X axis)"), c("nominal", "ordinal"), required = TRUE),
      opt_var1("group", L2("L\u00edneas separadas", "Separate lines"), c("nominal", "ordinal"), required = FALSE),
      opt_var1("panel", L2("Paneles", "Panels"), c("nominal", "ordinal"), required = FALSE))
  list(
    variables = vars,
    plot = c(list(error_choice(), level_option()),
             if (kind == "means") list(opt_choice("geom", L2("Representaci\u00f3n", "Representation"),
               list(bars = L2("Barras", "Bars"), points = L2("Puntos", "Points")))),
             list(opt_checkbox("raw", L2("Mostrar los casos", "Show the cases"), FALSE),
                  opt_checkbox("values", L2("Mostrar las medias", "Show the means"), FALSE))),
    conditions = list(ci_level = function(v) identical(v$error, "ci") || is.null(v$error)),
    flip = kind == "means", y0 = TRUE,
    run = function(data, options, ctx, T, style) {
      lang <- T("es", "en")
      level <- options$ci_level / 100
      geom <- if (kind == "means") options$geom else "lines"
      fac <- c(options$x, options$group, options$panel)
      fac <- fac[nzchar(fac)]
      figs <- list()
      one <- function(long, xlab, ylab, suffix, title) {
        if (!length(options$group)) long$g <- factor("")
        keys <- c("x", "g", if (length(options$panel)) "pn")
        sm <- do.call(rbind, lapply(split(long, long[keys], drop = TRUE), function(s) {
          cbind(s[1, keys, drop = FALSE], mean_error(s$y, options$error, level))
        }))
        grp <- length(options$group) > 0
        sm$label_y <- if (options$error != "none") sm$high else sm$mean
        dodge <- ggplot2::position_dodge(width = if (geom == "bars") .8 else .25)
        p <- ggplot2::ggplot(sm, ggplot2::aes(x = .data$x, y = .data$mean))
        if (geom == "bars") {
          p <- p + if (grp) ggplot2::geom_col(ggplot2::aes(fill = .data$g), position = dodge, width = .75, colour = "black", linewidth = .3)
                   else ggplot2::geom_col(fill = style_fill(style), width = .65, colour = "black", linewidth = .3)
        }
        if (isTRUE(options$raw)) p <- p + if (grp) ggplot2::geom_point(data = long, ggplot2::aes(x = .data$x, y = .data$y, fill = .data$g),
          position = ggplot2::position_jitterdodge(jitter.width = .12, dodge.width = if (geom == "bars") .8 else .25), shape = 21,
          alpha = .35, size = .9, colour = "grey30", show.legend = FALSE)
          else ggplot2::geom_point(data = long, ggplot2::aes(x = .data$x, y = .data$y), position = ggplot2::position_jitter(width = .1, height = 0),
                                   alpha = .3, size = .9, colour = "grey30")
        if (options$error != "none") p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low, ymax = .data$high, group = .data$g),
                                                                     width = .15, position = if (grp) dodge else "identity", linewidth = .45)
        if (geom != "bars") {
          if (geom == "lines") p <- p + if (grp) ggplot2::geom_line(ggplot2::aes(colour = .data$g, linetype = .data$g, group = .data$g), position = dodge, linewidth = .7)
                                        else ggplot2::geom_line(ggplot2::aes(group = 1), linewidth = .7)
          p <- p + if (grp) ggplot2::geom_point(ggplot2::aes(colour = .data$g, shape = .data$g), position = dodge, size = 2.6, fill = "white", stroke = .9)
                   else ggplot2::geom_point(shape = 21, fill = "white", size = 2.6, stroke = .9)
        }
        if (isTRUE(options$values)) p <- p + ggplot2::geom_text(ggplot2::aes(label = format_number(.data$mean, ctx$settings$decimals, lang),
          group = .data$g, y = .data$label_y), position = if (grp) dodge else "identity",
          vjust = -.6, size = style$size / 3.3, family = plot_family(style$font))
        if (length(options$panel)) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$pn))
        if (geom == "bars") p <- p + num_scale("y", lang, expand = ggplot2::expansion(mult = c(0, .08))) else p <- p + num_scale("y", lang)
        list(plot = p, x = xlab, y = ylab, legend = if (grp) options$group, suffix = suffix, title = title, flip_ok = kind == "means",
             note = c(error_note(options$error, level, T),
                      if (isTRUE(options$raw)) T("Los puntos grises son los casos.", "Gray points are the cases.")))
      }
      vars <- options$vars
      if (kind == "means" && !length(options$x)) {
        d <- data[c(vars, options$group, options$panel)]
        long <- do.call(rbind, lapply(vars, function(v) {
          ok <- !is.na(d[[v]]) & stats::complete.cases(d[c(options$group, options$panel)])
          data.frame(x = v, y = d[[v]][ok], g = if (length(options$group)) d[[options$group]][ok] else NA,
                     pn = if (length(options$panel)) d[[options$panel]][ok] else NA)
        }))
        if (is.null(long) || !nrow(long)) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
        long$x <- factor(long$x, levels = vars)
        if (length(options$group)) long$g <- as_group(long$g)
        if (length(options$panel)) long$pn <- as_group(long$pn)
        figs[[1]] <- one(long, if (length(vars) > 1) T("Variable", "Variable") else NULL, if (length(vars) > 1) T("Media", "Mean") else vars, NULL,
                         paste0(T("Medias", "Means"), if (length(vars) == 1) paste0(T(" de ", " of "), vars)))
      } else {
        for (v in vars) {
          d <- viz_frame(data, v, fac)
          if (!nrow(d)) next
          long <- data.frame(x = d[[options$x]], y = d[[v]], g = if (length(options$group)) d[[options$group]] else NA,
                             pn = if (length(options$panel)) d[[options$panel]] else NA)
          figs[[length(figs) + 1]] <- one(long, options$x, v, v, paste0(if (kind == "means") T("Medias de ", "Means of ") else
            T("Medias e interacci\u00f3n: ", "Means and interaction: "), v))
        }
      }
      if (!length(figs)) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
      figs
    })
}

viz_def_lollipop <- function() list(
  variables = list(opt_var1("category", L2("Categor\u00edas", "Categories"), c("nominal", "ordinal")),
                   opt_var1("value", L2("Valor (opcional)", "Value (optional)"), c("continuous", "ordinal"), required = FALSE,
                            help = L2("Sin valor, se representa la frecuencia de cada categor\u00eda.", "Without a value, the frequency of each category is shown."))),
  plot = list(
    opt_choice("stat", L2("Resumen del valor", "Value summary"), list(mean = L2("Media", "Mean"), median = L2("Mediana", "Median"),
                                                                   sum = L2("Suma", "Sum"))),
    opt_choice("sort", L2("Orden", "Order"), list(desc = L2("De mayor a menor", "Descending"), asc = L2("De menor a mayor", "Ascending"),
                                                original = L2("El de las categor\u00edas", "Category order"))),
    opt_checkbox("horizontal", L2("Horizontal", "Horizontal"), TRUE),
    opt_checkbox("labels", L2("Mostrar los valores", "Show the values"), TRUE),
    opt_choice("count_scale", L2("Escala de la frecuencia", "Frequency scale"), list(count = L2("Recuento", "Count"), percent = L2("Porcentaje", "Percentage")))),
  conditions = list(stat = function(v) length(v$value) > 0, count_scale = function(v) !length(v$value)),
  y0 = TRUE,
  run = function(data, options, ctx, T, style) {
    lang <- T("es", "en")
    has_v <- length(options$value) > 0
    d <- viz_frame(data, if (has_v) options$value else character(0), options$category)
    if (!nrow(d)) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
    g <- d[[options$category]]
    val <- if (has_v) tapply(d[[options$value]], g, switch(options$stat, median = stats::median, sum = sum, mean)) else {
      t <- table(g); if (options$count_scale == "percent") 100 * t / sum(t) else t }
    df <- data.frame(cat = names(val), v = as.numeric(val))
    lev <- switch(options$sort, desc = df$cat[order(df$v)], asc = df$cat[order(-df$v)], rev(levels(g)))
    if (!isTRUE(options$horizontal)) lev <- rev(lev)
    df$cat <- factor(df$cat, levels = lev)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$cat, y = .data$v)) +
      ggplot2::geom_segment(ggplot2::aes(xend = .data$cat, y = 0, yend = .data$v), colour = "grey45", linewidth = .7) +
      ggplot2::geom_point(size = 3.6, colour = "black", fill = style_fill(style), shape = 21, stroke = .6)
    if (isTRUE(options$labels)) p <- p + ggplot2::geom_text(ggplot2::aes(label = format_number(.data$v, if (!has_v && options$count_scale == "count") 0
      else ctx$settings$decimals, lang)), nudge_y = diff(range(c(0, df$v))) * .06, size = style$size / 3.3, family = plot_family(style$font),
      hjust = if (isTRUE(options$horizontal)) 0 else .5)
    p <- p + num_scale("y", lang, expand = ggplot2::expansion(mult = c(0, .12)))
    if (isTRUE(options$horizontal)) p <- p + ggplot2::coord_flip()
    ylab <- if (has_v) paste0(switch(options$stat, mean = T("Media de ", "Mean of "), median = T("Mediana de ", "Median of "),
                                     sum = T("Suma de ", "Sum of ")), options$value)
            else if (options$count_scale == "percent") T("Porcentaje", "Percentage") else T("Frecuencia", "Count")
    list(list(plot = p, x = options$category, y = ylab, own_coord = isTRUE(options$horizontal),
              title = paste0(T("Piruleta: ", "Lollipop: "), ylab, T(" por ", " by "), options$category)))
  })

viz_def_profile <- function() list(
  variables = list(cont_vars("vars", L2("Variables del perfil", "Profile variables")), group_var()),
  plot = list(
    opt_choice("type", L2("Tipo", "Type"), list(parallel = L2("Coordenadas paralelas (perfil)", "Parallel coordinates (profile)"),
                                               radar = L2("Radar (ara\u00f1a)", "Radar (spider)"))),
    opt_choice("scale", L2("Escala", "Scale"), list(raw = L2("Puntuaciones directas", "Raw scores"), z = L2("Puntuaciones z (muestra total)", "z scores (whole sample)"),
                                                  pomp = L2("Porcentaje del m\u00e1ximo posible (POMP)", "Percent of maximum possible (POMP)"))),
    error_choice(), level_option(),
    opt_checkbox("cases", L2("L\u00edneas de cada caso", "Line of each case"), FALSE)),
  conditions = list(error = function(v) !identical(v$type, "radar"), ci_level = function(v) !identical(v$type, "radar") && identical(v$error, "ci"),
                    cases = function(v) !identical(v$type, "radar")),
  y0 = TRUE, ylim = TRUE, height = 12,
  run = function(data, options, ctx, T, style) {
    vars <- options$vars
    if (length(vars) < 3) viz_stop(T("Elige al menos tres variables.", "Choose at least three variables."))
    lang <- T("es", "en")
    d <- viz_frame(data, vars, options$group)
    if (!nrow(d)) viz_stop(T("No hay casos completos.", "There are no complete cases."))
    X <- as.matrix(d[vars])
    X <- switch(options$scale, z = scale(X), pomp = apply(X, 2, function(x) if (diff(range(x)) > 0) 100 * (x - min(x)) / diff(range(x)) else 0 * x), X)
    grp <- length(options$group) > 0
    g <- if (grp) d[[options$group]] else factor(rep(T("Total", "Total"), nrow(d)))
    level <- options$ci_level / 100
    sm <- do.call(rbind, lapply(levels(g), function(l) do.call(rbind, lapply(seq_along(vars), function(j)
      cbind(data.frame(g = l, var = vars[j], pos = j), mean_error(X[g == l, j], if (options$type == "radar") "none" else options$error, level))))))
    sm$g <- factor(sm$g, levels = levels(g)); sm$var <- factor(sm$var, levels = vars)
    ylab <- switch(options$scale, z = T("Puntuaci\u00f3n z media", "Mean z score"), pomp = T("POMP medio", "Mean POMP"), T("Media", "Mean"))
    if (options$type == "radar") {
      closed <- do.call(rbind, lapply(split(sm, sm$g), function(s) rbind(s, s[1, ])))
      p <- ggplot2::ggplot(closed, ggplot2::aes(x = .data$pos, y = .data$mean, group = .data$g)) +
        ggplot2::geom_polygon(ggplot2::aes(colour = .data$g, fill = .data$g), alpha = .12, linewidth = .8) +
        ggplot2::geom_point(ggplot2::aes(colour = .data$g), size = 2) +
        ggplot2::scale_x_continuous(breaks = seq_along(vars), labels = vars, limits = c(.5, length(vars) + .5)) +
        coord_radar(start = -pi / length(vars)) + num_scale("y", lang)
      if (!grp) p <- p + ggplot2::guides(colour = "none", fill = "none")
      return(list(list(plot = p, x = NULL, y = ylab, legend = if (grp) options$group, own_coord = TRUE, aspect = .85,
                       title = T("Perfil en radar", "Radar profile"),
                       theme = ggplot2::theme(axis.line = ggplot2::element_blank(), axis.title.x = ggplot2::element_blank(),
                                              panel.grid.major = ggplot2::element_line(colour = "grey85", linewidth = .3)))))
    }
    p <- ggplot2::ggplot(sm, ggplot2::aes(x = .data$var, y = .data$mean, group = .data$g))
    if (isTRUE(options$cases)) {
      cl <- data.frame(id = rep(seq_len(nrow(X)), length(vars)), var = factor(rep(vars, each = nrow(X)), levels = vars), y = c(X), g = rep(g, length(vars)))
      p <- p + ggplot2::geom_line(data = cl, ggplot2::aes(x = .data$var, y = .data$y, group = .data$id), colour = "grey70", alpha = .25, linewidth = .3)
    }
    dodge <- ggplot2::position_dodge(width = .15)
    if (options$error != "none") p <- p + if (grp) ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low, ymax = .data$high, colour = .data$g),
                                                                           width = .12, position = dodge, linewidth = .45)
                                          else ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low, ymax = .data$high), width = .12, linewidth = .45)
    p <- p + if (grp) list(ggplot2::geom_line(ggplot2::aes(colour = .data$g, linetype = .data$g), position = dodge, linewidth = .8),
                          ggplot2::geom_point(ggplot2::aes(colour = .data$g, shape = .data$g), position = dodge, size = 2.4))
             else list(ggplot2::geom_line(linewidth = .8), ggplot2::geom_point(shape = 21, fill = "white", size = 2.6, stroke = .9))
    p <- p + num_scale("y", lang)
    list(list(plot = p, x = NULL, y = ylab, legend = if (grp) options$group, title = T("Perfil de medias", "Means profile"),
              note = c(error_note(options$error, level, T), if (options$scale == "pomp") T("POMP = 100 (x \u2212 m\u00edn.) / (m\u00e1x. \u2212 m\u00edn.), con el m\u00ednimo y el m\u00e1ximo observados.",
                                                                                           "POMP = 100 (x \u2212 min) / (max \u2212 min), with the observed minimum and maximum."),
                       T(sprintf("*n* = %d casos completos.", nrow(d)), sprintf("*n* = %d complete cases.", nrow(d))))))
  })

# Composición -------------------------------------------------------------------------------

cat_vars <- function(id = "var", label = L2("Variable", "Variable")) opt_var1(id, label, c("nominal", "ordinal"))

viz_def_bars <- function() list(
  variables = list(cat_vars("var", L2("Variable (eje X)", "Variable (X axis)")), group_var("group", L2("Segunda variable (color)", "Second variable (color)")),
                   opt_var1("panel", L2("Paneles", "Panels"), c("nominal", "ordinal"), required = FALSE)),
  plot = list(
    opt_choice("position", L2("Barras de los grupos", "Group bars"), list(dodge = L2("Agrupadas", "Grouped"), stack = L2("Apiladas", "Stacked"),
                                                                         fill = L2("Apiladas al 100 %", "Stacked to 100%"))),
    opt_choice("scale", L2("Escala", "Scale"), list(count = L2("Recuento", "Count"), percent = L2("Porcentaje del total", "Percentage of the total"),
                                                   percent_x = L2("Porcentaje dentro de cada barra del eje X", "Percentage within each X bar"))),
    opt_checkbox("labels", L2("Mostrar los valores", "Show the values"), FALSE),
    opt_checkbox("sort", L2("Ordenar por frecuencia", "Sort by frequency"), FALSE)),
  conditions = list(position = function(v) length(v$group) > 0),
  flip = TRUE, y0 = FALSE,
  run = function(data, options, ctx, T, style) {
    lang <- T("es", "en")
    d <- viz_frame(data, character(0), c(options$var, options$group, options$panel))
    if (!nrow(d)) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
    grp <- length(options$group) > 0
    keys <- c(options$var, options$group, options$panel)
    tab <- as.data.frame(table(d[keys]), stringsAsFactors = FALSE)
    names(tab) <- c("x", if (grp) "g", if (length(options$panel)) "pn", "n")
    tab$x <- factor(tab$x, levels = levels(d[[options$var]]))
    if (grp) tab$g <- factor(tab$g, levels = levels(d[[options$group]]))
    if (length(options$panel)) tab$pn <- factor(tab$pn, levels = levels(d[[options$panel]]))
    pos <- if (grp) options$position else "dodge"
    tot <- if (length(options$panel)) stats::ave(tab$n, tab$pn, FUN = sum) else sum(tab$n)
    tab$v <- switch(options$scale, percent = 100 * tab$n / tot,
                    percent_x = 100 * tab$n / stats::ave(tab$n, interaction(tab$x, if (length(options$panel)) tab$pn else 1), FUN = sum), tab$n)
    if (pos == "fill") tab$v <- 100 * tab$n / stats::ave(tab$n, interaction(tab$x, if (length(options$panel)) tab$pn else 1), FUN = sum)
    if (isTRUE(options$sort)) tab$x <- factor(tab$x, levels = names(sort(tapply(tab$n, tab$x, sum), decreasing = TRUE)))
    position <- switch(pos, stack = "stack", fill = "stack", ggplot2::position_dodge(width = .8))
    p <- ggplot2::ggplot(tab, ggplot2::aes(x = .data$x, y = .data$v))
    p <- p + if (grp) ggplot2::geom_col(ggplot2::aes(fill = .data$g), position = position, width = .75, colour = "black", linewidth = .25)
             else ggplot2::geom_col(fill = style_fill(style), width = .65, colour = "black", linewidth = .25)
    if (isTRUE(options$labels)) {
      dec <- if (options$scale == "count" && pos != "fill") 0 else 1
      lab <- ggplot2::aes(label = format_number(.data$v, dec, lang), group = if (grp) .data$g else NULL)
      p <- p + if (pos %in% c("stack", "fill")) ggplot2::geom_text(lab, position = ggplot2::position_stack(vjust = .5), size = style$size / 3.3, family = plot_family(style$font))
               else ggplot2::geom_text(lab, position = if (grp) ggplot2::position_dodge(width = .8) else "identity", vjust = -.4,
                                       size = style$size / 3.3, family = plot_family(style$font))
    }
    if (length(options$panel)) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$pn))
    p <- p + num_scale("y", lang, expand = ggplot2::expansion(mult = c(0, .06)))
    ylab <- if (pos == "fill" || options$scale != "count") T("Porcentaje", "Percentage") else T("Frecuencia", "Count")
    list(list(plot = p, x = options$var, y = ylab, legend = if (grp) options$group, flip_ok = TRUE,
              title = paste0(T("Barras de ", "Bar chart of "), options$var, if (grp) paste0(T(" por ", " by "), options$group)),
              note = c(if (pos == "fill") T("Porcentajes dentro de cada barra.", "Percentages within each bar."),
                       if (options$scale == "percent_x" && pos != "fill") T("Porcentajes dentro de cada categor\u00eda del eje X.", "Percentages within each X category."),
                       T(sprintf("*N* = %d.", nrow(d)), sprintf("*N* = %d.", nrow(d))))))
  })

viz_def_mosaic <- function() list(
  variables = list(cat_vars("x", L2("Variable de las columnas (anchura)", "Column variable (width)")),
                   cat_vars("y", L2("Variable de las filas (altura)", "Row variable (height)"))),
  plot = list(
    opt_choice("fill_by", L2("Color", "Color"), list(category = L2("Categor\u00eda de las filas", "Row category"),
                                                    residuals = L2("Residuos tipificados de Pearson", "Pearson standardized residuals"))),
    opt_checkbox("labels", L2("Mostrar los porcentajes", "Show the percentages"), TRUE)),
  y0 = FALSE, xlim = FALSE, ylim = FALSE,
  run = function(data, options, ctx, T, style) {
    lang <- T("es", "en")
    d <- viz_frame(data, character(0), c(options$x, options$y))
    tab <- table(d[[options$x]], d[[options$y]])
    if (sum(tab) == 0 || nrow(tab) < 1) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
    n <- sum(tab); w <- rowSums(tab) / n
    gap <- .01
    x0 <- cumsum(c(0, utils::head(w, -1))) + gap * (seq_along(w) - 1); x1 <- x0 + w
    E <- outer(rowSums(tab), colSums(tab)) / n
    res <- (tab - E) / sqrt(ifelse(E > 0, E, NA))
    df <- do.call(rbind, lapply(seq_len(nrow(tab)), function(i) {
      h <- if (sum(tab[i, ])) tab[i, ] / sum(tab[i, ]) else 0 * tab[i, ]
      y1 <- cumsum(h); y0 <- y1 - h
      data.frame(xmin = x0[i], xmax = x1[i], ymin = unname(as.numeric(y0)), ymax = unname(as.numeric(y1)), xc = (x0[i] + x1[i]) / 2, yc = (y0 + y1) / 2,
                 xcat = rownames(tab)[i], ycat = factor(colnames(tab), levels = colnames(tab)), pct = 100 * as.numeric(h), res = as.numeric(res[i, ]),
                 row.names = NULL)
    }))
    p <- ggplot2::ggplot(df)
    p <- p + if (options$fill_by == "residuals") list(ggplot2::geom_rect(ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$ymin, ymax = .data$ymax,
                                                                                    fill = pmax(pmin(.data$res, 4), -4)), colour = "white", linewidth = .6),
                                                    ggplot2::scale_fill_gradient2(low = "#2166ac", mid = "grey95", high = "#b2182b", midpoint = 0, limits = c(-4, 4),
                                                                                  name = T("Residuo", "Residual")))
             else ggplot2::geom_rect(ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$ymin, ymax = .data$ymax, fill = .data$ycat),
                                     colour = "white", linewidth = .6)
    if (isTRUE(options$labels)) p <- p + ggplot2::geom_text(data = df[df$pct > 0, ], ggplot2::aes(x = .data$xc, y = .data$yc,
      label = paste0(format_number(.data$pct, 0, lang), "\u00a0%")), size = style$size / 3.4, family = plot_family(style$font))
    p <- p + ggplot2::scale_x_continuous(breaks = (x0 + x1) / 2, labels = rownames(tab), expand = c(0, 0)) +
      ggplot2::scale_y_continuous(labels = function(b) paste0(format_number(100 * b, 0, lang), "\u00a0%"), expand = c(0, 0))
    list(list(plot = p, x = options$x, y = paste0(options$y, T(" (% en cada columna)", " (% in each column)")),
              legend = if (options$fill_by == "category") options$y, own_coord = FALSE,
              title = paste0(T("Mosaico de ", "Mosaic plot of "), options$y, T(" por ", " by "), options$x),
              theme = ggplot2::theme(axis.line = ggplot2::element_blank(), panel.grid = ggplot2::element_blank()),
              note = c(T("La anchura de cada columna es proporcional a su frecuencia.", "The width of each column is proportional to its frequency."),
                       if (options$fill_by == "residuals") T("Rojo: m\u00e1s casos de los esperados si fueran independientes; azul: menos.",
                                                            "Red: more cases than expected under independence; blue: fewer."),
                       T(sprintf("*N* = %d.", n), sprintf("*N* = %d.", n)))))
  })

viz_def_pie <- function() list(
  variables = list(cat_vars()),
  plot = list(
    opt_checkbox("donut", L2("Anillo (donut)", "Ring (donut)"), FALSE),
    opt_checkbox("sort", L2("Ordenar por frecuencia", "Sort by frequency"), FALSE),
    opt_choice("labels", L2("Etiquetas", "Labels"), list(percent = L2("Porcentajes", "Percentages"), count = L2("Recuentos", "Counts"),
                                                       both = L2("Recuentos y porcentajes", "Counts and percentages"), none = L2("Ninguna", "None")))),
  y0 = FALSE, xlim = FALSE, ylim = FALSE,
  run = function(data, options, ctx, T, style) {
    lang <- T("es", "en")
    d <- viz_frame(data, character(0), options$var)
    if (!nrow(d)) viz_stop(T("No hay datos suficientes.", "There are not enough data."))
    t <- table(d[[options$var]])
    df <- data.frame(cat = names(t), n = as.numeric(t))
    lev <- if (isTRUE(options$sort)) df$cat[order(-df$n)] else df$cat
    df$cat <- factor(df$cat, levels = lev)
    df <- df[order(df$cat), ]
    df$pct <- 100 * df$n / sum(df$n)
    df$lab <- switch(options$labels, percent = paste0(format_number(df$pct, 1, lang), "\u00a0%"), count = as.character(df$n),
                     both = paste0(df$n, " (", format_number(df$pct, 1, lang), "\u00a0%)"), "")
    df$lab[df$n == 0] <- ""
    x <- if (isTRUE(options$donut)) 2 else 1
    p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = .data$n, fill = .data$cat)) +
      ggplot2::geom_col(width = 1, colour = "white", linewidth = .6)
    if (options$labels != "none") p <- p + ggplot2::geom_text(ggplot2::aes(label = .data$lab), position = ggplot2::position_stack(vjust = .5),
                                                              size = style$size / 3.3, family = plot_family(style$font))
    if (isTRUE(options$donut)) p <- p + ggplot2::xlim(.5, 2.5)
    p <- p + ggplot2::coord_polar(theta = "y", direction = -1)
    list(list(plot = p, x = NULL, y = NULL, legend = options$var, own_coord = TRUE, no_axes = TRUE, aspect = .8,
              title = paste0(T("Sectores de ", "Pie chart of "), options$var),
              theme = ggplot2::theme(axis.line = ggplot2::element_blank(), axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                                     axis.title = ggplot2::element_blank(), panel.grid = ggplot2::element_blank(), panel.border = ggplot2::element_blank(),
                                     panel.background = ggplot2::element_blank(), legend.position = "right"),
              note = T(sprintf("*N* = %d.", sum(df$n)), sprintf("*N* = %d.", sum(df$n)))))
  })

# Evolución ---------------------------------------------------------------------------------

viz_def_lines <- function(kind) list(
  variables = list(cont_vars("measures", L2("Medidas repetidas (en orden)", "Repeated measures (in order)")), group_var()),
  plot = c(list(opt_text("labels", L2("Nombres de los momentos", "Time point names"), placeholder = L2("pre; post; seguimiento", "pre; post; follow-up"),
                         help = L2("Separados por punto y coma, en el orden de las medidas. En blanco, los nombres de las variables.",
                                   "Separated by semicolons, in the order of the measures. If blank, the variable names."))),
           if (kind == "lines") list(error_choice(), level_option(),
             opt_choice("error_within", L2("Tipo de barras", "Bar type"),
                        list(within = L2("Intra-sujetos (Cousineau-Morey)", "Within-subjects (Cousineau-Morey)"),
                             between = L2("Entre sujetos", "Between subjects")),
                        help = L2("Las intra-sujetos eliminan las diferencias individuales y permiten comparar los momentos (Morey, 2008).",
                                  "Within-subject bars remove individual differences and allow time points to be compared (Morey, 2008).")),
             opt_checkbox("points_cases", L2("Mostrar los casos", "Show the cases"), FALSE))
           else list(opt_checkbox("mean_line", L2("L\u00ednea de la media", "Mean line"), TRUE),
                     opt_checkbox("facet", L2("Un panel por grupo", "One panel per group"), FALSE),
                     opt_slider("alpha", L2("Opacidad de las trayectorias (%)", "Trajectory opacity (%)"), 35, min = 5, max = 100, step = 5))),
  conditions = if (kind == "lines") list(ci_level = function(v) identical(v$error, "ci") || is.null(v$error),
                                          error_within = function(v) !identical(v$error, "none"))
               else list(facet = function(v) length(v$group) > 0),
  y0 = TRUE,
  run = function(data, options, ctx, T, style) {
    m <- options$measures
    if (length(m) < 2) viz_stop(T("Elige al menos dos medidas repetidas.", "Choose at least two repeated measures."))
    lang <- T("es", "en")
    labs <- if (!is.null(options$labels) && nzchar(trimws(options$labels))) trimws(strsplit(options$labels, ";")[[1]]) else m
    if (length(labs) != length(m)) labs <- m
    d <- viz_frame(data, m, options$group)
    if (!nrow(d)) viz_stop(T("No hay casos completos.", "There are no complete cases."))
    grp <- length(options$group) > 0
    long <- data.frame(id = rep(seq_len(nrow(d)), length(m)), t = factor(rep(labs, each = nrow(d)), levels = labs),
                       y = unlist(d[m], use.names = FALSE), g = if (grp) rep(d[[options$group]], length(m)) else factor(""))
    if (kind == "lines") {
      level <- options$ci_level / 100
      within <- !identical(options$error_within, "between") && options$error %in% c("ci", "se")
      J <- length(m)
      if (within) {
        # Cousineau-Morey: se resta la media de cada caso y se suma la de su grupo; corrección sqrt(J / (J - 1)).
        sm_i <- stats::ave(long$y, long$id, FUN = mean)
        long$yn <- long$y - sm_i + stats::ave(sm_i, long$g, FUN = mean)
      }
      sm <- do.call(rbind, lapply(split(long, list(long$t, long$g), drop = TRUE), function(s) {
        e <- mean_error(s$y, options$error, level)
        if (within) {
          se <- stats::sd(s$yn) / sqrt(nrow(s)) * sqrt(J / (J - 1))
          half <- if (options$error == "ci") stats::qt((1 + level) / 2, nrow(s) - 1) * se else se
          e$low <- e$mean - half; e$high <- e$mean + half
        }
        cbind(s[1, c("t", "g")], e)
      }))
      dodge <- ggplot2::position_dodge(width = .15)
      p <- ggplot2::ggplot(sm, ggplot2::aes(x = .data$t, y = .data$mean, group = .data$g))
      if (isTRUE(options$points_cases)) p <- p + ggplot2::geom_point(data = long, ggplot2::aes(x = .data$t, y = .data$y),
        position = ggplot2::position_jitter(width = .06, height = 0), alpha = .25, size = .8, colour = "grey30")
      if (options$error != "none") p <- p + if (grp) ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low, ymax = .data$high, colour = .data$g),
                                                                             width = .12, position = dodge, linewidth = .45)
                                            else ggplot2::geom_errorbar(ggplot2::aes(ymin = .data$low, ymax = .data$high), width = .12, linewidth = .45)
      p <- p + if (grp) list(ggplot2::geom_line(ggplot2::aes(colour = .data$g, linetype = .data$g), position = dodge, linewidth = .8),
                             ggplot2::geom_point(ggplot2::aes(colour = .data$g, shape = .data$g), position = dodge, size = 2.6))
               else list(ggplot2::geom_line(linewidth = .8), ggplot2::geom_point(shape = 21, fill = "white", size = 2.6, stroke = .9))
      p <- p + num_scale("y", lang)
      return(list(list(plot = p, x = NULL, y = T("Media", "Mean"), legend = if (grp) options$group, title = T("Medias de las medidas repetidas", "Means of the repeated measures"),
                       note = c(error_note(options$error, level, T),
                                if (within) T("Barras intra-sujetos (Cousineau-Morey): sin las diferencias individuales.",
                                              "Within-subject bars (Cousineau-Morey): without individual differences."),
                                T(sprintf("*n* = %d casos completos.", nrow(d)), sprintf("*n* = %d complete cases.", nrow(d)))))))
    }
    a <- options$alpha / 100
    p <- ggplot2::ggplot(long, ggplot2::aes(x = .data$t, y = .data$y, group = .data$id))
    p <- p + if (grp) ggplot2::geom_line(ggplot2::aes(colour = .data$g), alpha = a, linewidth = .4)
             else ggplot2::geom_line(colour = "grey30", alpha = a, linewidth = .4)
    if (isTRUE(options$mean_line)) {
      mm <- stats::aggregate(y ~ t + g, long, mean)
      p <- p + if (grp && !isTRUE(options$facet)) ggplot2::geom_line(data = mm, ggplot2::aes(x = .data$t, y = .data$y, group = .data$g, colour = .data$g), linewidth = 1.4)
               else ggplot2::geom_line(data = mm, ggplot2::aes(x = .data$t, y = .data$y, group = .data$g), colour = style_accent(style), linewidth = 1.4)
    }
    if (grp && isTRUE(options$facet)) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$g))
    p <- p + num_scale("y", lang)
    list(list(plot = p, x = NULL, y = T("Puntuaci\u00f3n", "Score"), legend = if (grp) options$group, title = T("Trayectorias individuales", "Individual trajectories"),
              note = c(if (isTRUE(options$mean_line)) T("La l\u00ednea gruesa es la media.", "The thick line is the mean."),
                       T(sprintf("*n* = %d casos completos.", nrow(d)), sprintf("*n* = %d complete cases.", nrow(d))))))
  })

# Coordenadas de radar: polares con segmentos rectos entre los ejes.
coord_radar <- function(start = 0) {
  ggplot2::ggproto("CoordRadar", ggplot2::CoordPolar, theta = "x", r = "y", start = start, direction = 1, clip = "on",
                   is_linear = function(coord) TRUE)
}

# Banda simultánea sensible a las colas (Aldor-Noiman et al., 2013): se
# busca el nivel puntual γ con el que una muestra normal queda entera dentro
# de la banda con probabilidad `level` (por simulación, semilla fija).
ts_band_level <- function(n, level, sims = 2000) {
  key <- paste(n, level)
  if (!is.null(ts_cache[[key]])) return(ts_cache[[key]])
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (is.null(old)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old, envir = globalenv()))
  set.seed(20261210)
  U <- t(apply(matrix(stats::runif(sims * n), sims), 1, sort))
  i <- seq_len(n)
  # Para cada muestra, el menor γ puntual que la deja fuera.
  pmin_out <- apply(U, 1, function(u) min(2 * pmin(stats::pbeta(u, i, n - i + 1), 1 - stats::pbeta(u, i, n - i + 1))))
  g <- unname(stats::quantile(pmin_out, 1 - level, type = 1))
  ts_cache[[key]] <- g
  g
}
ts_cache <- new.env(parent = emptyenv())
