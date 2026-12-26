# Visualización: marco común de los gráficos -------------------------------------------
#
# Cada gráfico de Visualización es un análisis del área "visual" con:
# - Variables (propias de cada gráfico).
# - "Gráfico": opciones propias (tipo, elementos, barras de error...).
# - "Títulos y ejes": título y nota de la figura, nombres de los ejes y de la
#   leyenda, límites de los ejes, eje Y desde 0 e intercambio de ejes.
# - "Estilo": cada elemento del estilo global (Opciones > Estilo de los
#   gráficos) se puede cambiar en este gráfico; "Estilo global" lo deja como
#   está. Tamaño de la figura en centímetros.
#
# Los gráficos están en R/viz_graphs.R; viz_entry() los da de alta con el id,
# el menú, el orden y las palabras clave del catálogo.

viz_entry <- function(id, title, menu, keywords = NULL, order = 100, area = "visual") {
  def <- viz_defs()[[id]]
  if (is.null(def)) return(planned(id, title, menu, keywords = keywords, order = order, area = area))
  common <- viz_common_conditions(def)
  comet_analysis(
    id = id, title = title, menu = menu, area = area, order = order, keywords = keywords,
    options = viz_options(def),
    run = function(data, options, ctx) viz_run(def, data, options, ctx, title),
    conditions = c(def$conditions, common))
}

L2 <- function(es, en) list(es = es, en = en)

# Opciones comunes ---------------------------------------------------------------------
viz_options <- function(def) {
  text <- list(
    opt_text("viz_title", L2("T\u00edtulo de la figura", "Figure title"),
             placeholder = L2("Autom\u00e1tico", "Automatic")),
    opt_text("viz_note", L2("Nota de la figura", "Figure note"), rows = 2),
    opt_text("viz_xlab", L2("Nombre del eje X", "X axis label"), placeholder = L2("Autom\u00e1tico", "Automatic")),
    opt_text("viz_ylab", L2("Nombre del eje Y", "Y axis label"), placeholder = L2("Autom\u00e1tico", "Automatic")))
  if (isTRUE(def$xlim)) text <- c(text, list(
    opt_text("viz_xlim", L2("L\u00edmites del eje X (m\u00edn.; m\u00e1x.)", "X axis limits (min; max)"), placeholder = "0; 10")))
  if (!isFALSE(def$ylim)) text <- c(text, list(
    opt_text("viz_ylim", L2("L\u00edmites del eje Y (m\u00edn.; m\u00e1x.)", "Y axis limits (min; max)"), placeholder = "0; 10")))
  text <- c(text, list(opt_text("viz_legend_title", L2("T\u00edtulo de la leyenda", "Legend title"), placeholder = L2("Autom\u00e1tico", "Automatic"))))
  if (isTRUE(def$y0)) text <- c(text, list(opt_checkbox("viz_y0", L2("Iniciar el eje Y en 0", "Start the Y axis at 0"), FALSE)))
  if (isTRUE(def$flip)) text <- c(text, list(opt_checkbox("viz_flip", L2("Intercambiar los ejes (horizontal)", "Swap axes (horizontal)"), FALSE)))
  ch <- plot_style_choices()
  glob <- list(global = L2("Estilo global", "Global style"))
  st <- list(
    opt_choice("st_font", L2("Tipo de letra", "Font"), c(glob, ch$font)),
    opt_choice("st_size", L2("Tama\u00f1o de la letra", "Font size"),
               c(glob, stats::setNames(as.list(as.character(c(8:16, 18, 20))), c(8:16, 18, 20)))),
    opt_choice("st_theme", L2("Tema", "Theme"), c(glob, ch$theme)),
    opt_choice("st_grid", L2("Cuadr\u00edcula", "Grid"), c(glob, ch$grid)),
    opt_choice("st_legend", L2("Leyenda", "Legend"), c(glob, ch$legend)),
    opt_choice("st_palette", L2("Paleta de los grupos", "Group palette"), c(glob, ch$palette)),
    opt_choice("st_fill", L2("Relleno (una sola serie)", "Fill (single series)"), c(glob, ch$fill)),
    opt_choice("st_accent", L2("L\u00edneas de referencia", "Reference lines"), c(glob, ch$accent)),
    opt_number("viz_width", L2("Ancho (cm)", "Width (cm)"), def$width %||% 16, min = 5, max = 40, step = 0.5),
    opt_number("viz_height", L2("Alto (cm)", "Height (cm)"), def$height %||% 11, min = 4, max = 40, step = 0.5))
  c(list(do.call(opt_section, c(list("variables"), def$variables))),
    list(do.call(opt_section, c(list("custom", label = L2("Gr\u00e1fico", "Plot")), def$plot))),
    list(do.call(opt_section, c(list("custom", label = L2("T\u00edtulos y ejes", "Titles and axes")), text))),
    list(do.call(opt_section, c(list("custom", label = L2("Estilo", "Style")), st))))
}

viz_common_conditions <- function(def) {
  list()
}

# Estilo del gráfico: el global con los cambios de este gráfico.
viz_style <- function(options, ctx) {
  st <- clean_plot_style(ctx$settings$plot_style)
  for (k in c("font", "theme", "grid", "legend", "palette", "fill", "accent")) {
    v <- options[[paste0("st_", k)]]
    if (!is.null(v) && !identical(v, "global")) st[[k]] <- v
  }
  if (!is.null(options$st_size) && !identical(options$st_size, "global")) st$size <- as.numeric(options$st_size)
  clean_plot_style(st)
}

# "a; b" o "a, b" -> c(a, b); NULL si está vacío o no es válido.
parse_limits <- function(x) {
  if (is.null(x) || !nzchar(trimws(x))) return(NULL)
  parts <- strsplit(trimws(x), "\\s*[;]\\s*|\\s+")[[1]]
  if (length(parts) != 2) parts <- strsplit(trimws(x), "\\s*,\\s*")[[1]]
  v <- suppressWarnings(as.numeric(chartr(",", ".", parts)))
  if (length(v) != 2 || any(is.na(v)) || v[1] >= v[2]) return(NULL)
  v
}

viz_run <- function(def, data, options, ctx, title) {
  lang <- ctx$lang
  T <- function(es, en) if (lang == "es") es else en
  style <- viz_style(options, ctx)
  # Una misma variable no puede ser a la vez la representada y la que forma los grupos.
  is_num <- vapply(def$variables, function(o) "continuous" %in% o$measures, TRUE)
  chosen <- function(k) unlist(lapply(def$variables[k], function(o) options[[o$id]]))
  both <- intersect(chosen(is_num), chosen(!is_num))
  both <- both[nzchar(both)]
  if (length(both)) return(results(error_message(T(
    paste0("La variable ", both[1], " est\u00e1 en dos cajas: elige otra para formar los grupos."),
    paste0("Variable ", both[1], " is in two boxes: choose another one to form the groups.")))))
  # Las ordinales de las cajas que piden números, con sus códigos (como en los análisis).
  for (o in def$variables) if ("continuous" %in% o$measures)
    for (v in options[[o$id]]) if (is.factor(data[[v]])) data[[v]] <- item_scores(data[[v]], ctx$dataset$vars[[v]])
  out <- tryCatch(with_plot_style(style, def$run(data, options, ctx, T, style)),
                  comet_viz_error = function(e) e)
  if (inherits(out, "comet_viz_error")) return(results(error_message(conditionMessage(out))))
  # out: lista de figuras (cada una: plot, title, note, labels, flip_ok...) y notas.
  items <- list()
  multi <- sum(!vapply(out, inherits, TRUE, "comet_item")) > 1
  for (f in out) {
    if (inherits(f, "comet_item")) { items[[length(items) + 1]] <- f; next }
    # La figura se dibuja aquí (result_plot), así que la paleta del gráfico tiene que estar
    # activa también al terminarla, no solo al construirla.
    items[[length(items) + 1]] <- with_plot_style(style, viz_finish(f, options, style, T, localize(title, lang), multi))
  }
  do.call(results, items)
}

viz_stop <- function(msg) stop(structure(class = c("comet_viz_error", "error", "condition"), list(message = msg, call = NULL)))

# Completa una figura: nombres, límites, ejes, tema y tamaño.
viz_finish <- function(f, options, style, T, default_title, multi = FALSE) {
  p <- f$plot
  lab <- function(x, auto) if (!is.null(x) && nzchar(trimws(x))) x else auto
  labs <- list()
  if (!isTRUE(f$no_axes)) {
    labs["x"] <- list(lab(options$viz_xlab, f$x))
    labs["y"] <- list(lab(options$viz_ylab, f$y))
  }
  if (!is.null(options$viz_legend_title) && nzchar(trimws(options$viz_legend_title))) {
    labs$colour <- labs$fill <- labs$linetype <- labs$shape <- options$viz_legend_title
  } else if (!is.null(f$legend)) labs$colour <- labs$fill <- labs$linetype <- labs$shape <- f$legend
  p <- p + do.call(ggplot2::labs, labs)
  xl <- parse_limits(options$viz_xlim); yl <- parse_limits(options$viz_ylim)
  flip <- isTRUE(options$viz_flip) && isTRUE(f$flip_ok)
  if (isTRUE(options$viz_y0) && !isTRUE(f$no_axes)) p <- p + ggplot2::expand_limits(y = 0)
  if (!isTRUE(f$own_coord)) {
    p <- p + if (flip) ggplot2::coord_flip(xlim = xl, ylim = yl) else ggplot2::coord_cartesian(xlim = xl, ylim = yl)
  }
  p <- p + comet_theme(style)
  if (!is.null(f$theme)) p <- p + f$theme
  note <- c(f$note, if (!is.null(options$viz_note) && nzchar(trimws(options$viz_note))) options$viz_note)
  user <- options$viz_title
  ttl <- if (!is.null(user) && nzchar(trimws(user))) {
    if (multi && !is.null(f$suffix)) paste0(user, ": ", f$suffix) else user
  } else f$title %||% default_title
  w <- (options$viz_width %||% 16) / 2.54
  h <- (options$viz_height %||% 11) / 2.54
  if (!is.null(f$aspect)) h <- w * f$aspect
  it <- result_plot(p, title = ttl, note = if (length(note)) paste(note, collapse = " "), width = w, height = h)
  it$resizable <- TRUE
  it
}

# Utilidades ---------------------------------------------------------------------------

as_group <- function(x) {
  g <- if (is.factor(x)) x else factor(x)
  droplevels(g)
}

# Media con barras de error: IC (t), ET o DT.
mean_error <- function(y, type = "ci", level = .95) {
  y <- y[!is.na(y)]
  n <- length(y); m <- if (n) mean(y) else NA
  s <- if (n > 1) stats::sd(y) else NA
  half <- switch(type,
    ci = if (n > 1) stats::qt((1 + level) / 2, n - 1) * s / sqrt(n) else NA,
    se = if (n > 1) s / sqrt(n) else NA,
    sd = s, none = NA)
  data.frame(n = n, mean = m, low = m - half, high = m + half)
}

error_note <- function(type, level, T) {
  lv <- format_number(level * 100, if ((level * 100) %% 1 == 0) 0 else 1, T("es", "en"))
  switch(type,
    ci = T(sprintf("Barras de error: IC %s %% de la media.", lv), sprintf("Error bars: %s%% CI of the mean.", lv)),
    se = T("Barras de error: \u00b11 error t\u00edpico.", "Error bars: \u00b11 standard error."),
    sd = T("Barras de error: \u00b11 desviaci\u00f3n t\u00edpica.", "Error bars: \u00b11 standard deviation."),
    NULL)
}

error_choice <- function(id = "error") opt_choice(id, L2("Barras de error", "Error bars"),
  list(ci = L2("Intervalo de confianza de la media", "Confidence interval of the mean"), se = L2("Error t\u00edpico", "Standard error"),
       sd = L2("Desviaci\u00f3n t\u00edpica", "Standard deviation"), none = L2("Ninguna", "None")))

level_option <- function(id = "ci_level") opt_number(id, L2("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1)

# Datos completos de unas columnas (con el grupo como factor).
viz_frame <- function(data, cols, groups = character(0)) {
  cols <- cols[nzchar(cols)]
  d <- data[unique(c(cols, groups))]
  d <- d[stats::complete.cases(d), , drop = FALSE]
  for (g in groups) d[[g]] <- as_group(d[[g]])
  d
}

opt_var1 <- function(id, label, measures, required = TRUE, help = NULL)
  opt_variables(id, label, measures = measures, multiple = FALSE, required = required, help = help)

group_var <- function(id = "group", label = L2("Grupos (color)", "Groups (colour)"), required = FALSE, help = NULL)
  opt_var1(id, label, c("nominal", "ordinal"), required = required, help = help)

# Escala del eje con el separador decimal en uso.
num_scale <- function(axis = "y", lang = "es", ...) {
  if (axis == "y") ggplot2::scale_y_continuous(labels = axis_labels(lang), ...)
  else ggplot2::scale_x_continuous(labels = axis_labels(lang), ...)
}
