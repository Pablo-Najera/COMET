# Motor de estilo de los gráficos -------------------------------------------------------
#
# Un estilo global (Opciones > Estilo de los gráficos) que se aplica a todos
# los gráficos, los de los análisis y los de Visualización; en cada gráfico de
# Visualización se puede cambiar cualquier elemento del estilo.
#
# - plot_style_defaults(): estilo por defecto (APA: fondo blanco, sin
#   cuadrícula, letra sin serifa; paleta de Okabe-Ito, apta para daltónicos).
# - current_style(): el estilo en uso (lo fija run_analysis con
#   with_plot_style()).
# - theme_apa(): tema de ggplot2 del estilo en uso (nombre histórico).
# - style_fill(), style_accent(): color de relleno de una sola serie y color
#   de las líneas de referencia (curvas, rectas de regresión).
# - Las escalas discretas de color y relleno siguen la paleta del estilo
#   (opciones ggplot2.discrete.colour y ggplot2.discrete.fill).

#' Estilo de los gráficos por defecto
#'
#' @return Lista con la letra (`font`), su tamaño (`size`), el tema
#'   (`theme`), la cuadrícula (`grid`), la posición de la leyenda
#'   (`legend`), la paleta de los grupos (`palette`), el color de relleno de
#'   una sola serie (`fill`) y el de las líneas de referencia (`accent`).
#' @export
plot_style_defaults <- function() {
  list(font = "plex", size = 11, theme = "apa", grid = "none", legend = "bottom",
       palette = "okabe", fill = "grey", accent = "ochre")
}

# Valores posibles de cada elemento del estilo (con su rótulo).
plot_style_choices <- function() {
  L <- function(es, en) list(es = es, en = en)
  list(
    font = list(plex = L("IBM Plex Sans (predeterminada)", "IBM Plex Sans (default)"),
                sourceserif = L("Source Serif 4 (con serifa)", "Source Serif 4 (serif)"),
                sans = L("Arial o Helvetica (sin serifa)", "Arial or Helvetica (sans serif)"),
                serif = L("Times New Roman (con serifa)", "Times New Roman (serif)"),
                mono = L("Monoespaciada", "Monospaced"),
                Calibri = "Calibri", Georgia = "Georgia", Verdana = "Verdana"),
    theme = list(apa = L("APA (ejes, sin marco)", "APA (axes, no frame)"),
                 minimal = L("Minimalista", "Minimal"),
                 bw = L("Blanco y negro (con marco)", "Black and white (framed)"),
                 light = L("Claro", "Light"),
                 gray = L("Fondo gris (ggplot2)", "Gray background (ggplot2)")),
    grid = list(none = L("Sin cuadr\u00edcula", "No grid"), major = L("L\u00edneas principales", "Major lines"),
                all = L("Principales y secundarias", "Major and minor lines")),
    legend = list(bottom = L("Abajo", "Bottom"), right = L("A la derecha", "Right"), top = L("Arriba", "Top"),
                  left = L("A la izquierda", "Left"), none = L("Sin leyenda", "No legend")),
    palette = list(okabe = L("Okabe-Ito (apta para daltonismo)", "Okabe-Ito (color-blind safe)"),
                   grey = L("Escala de grises", "Grayscale"), viridis = "Viridis",
                   set2 = L("Suave (Set2)", "Soft (Set2)"), dark2 = L("Intensa (Dark2)", "Strong (Dark2)"),
                   tableau = "Tableau", blues = L("Azules", "Blues")),
    fill = colour_choices(),
    accent = colour_choices())
}

colour_choices <- function() {
  L <- function(es, en) list(es = es, en = en)
  list(grey = L("Gris", "Gray"), black = L("Negro", "Black"), ochre = L("Ocre", "Ochre"), blue = L("Azul", "Blue"),
       green = L("Verde", "Green"), red = L("Rojo", "Red"), orange = L("Naranja", "Orange"), purple = L("Morado", "Purple"))
}

colour_hex <- function(name) {
  c(grey = "#9aa1aa", black = "#333333", ochre = "#b37a00", blue = "#3b6ea5", green = "#4d9078", red = "#b4574b",
    orange = "#e69f00", purple = "#7b5ea7")[[name]]
}

# Colores de una paleta (se interpolan si hacen falta más de los que tiene).
palette_values <- function(name, n) {
  base <- switch(name,
    okabe = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7", "#000000"),
    viridis = c("#440154", "#46337E", "#365C8D", "#277F8E", "#1FA187", "#4AC16D", "#9FDA3A", "#FDE725"),
    set2 = c("#66C2A5", "#FC8D62", "#8DA0CB", "#E78AC3", "#A6D854", "#FFD92F", "#E5C494", "#B3B3B3"),
    dark2 = c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D", "#666666"),
    tableau = c("#4E79A7", "#F28E2B", "#E15759", "#76B7B2", "#59A14F", "#EDC948", "#B07AA1", "#FF9DA7", "#9C755F", "#BAB0AC"),
    grey = NULL, blues = NULL)
  if (name == "grey") return(grDevices::grey.colors(n, start = 0.2, end = 0.85))
  if (name == "blues") return(grDevices::colorRampPalette(c("#c6dbef", "#2171b5", "#08306b"))(n))
  if (name %in% c("viridis")) return(grDevices::colorRampPalette(base)(max(n, 1))[seq_len(n)])
  # Paletas cualitativas: se repiten si hacen falta más colores.
  rep_len(base, n)
}

# Valida un estilo (de los ajustes recordados o de las opciones).
clean_plot_style <- function(x) {
  d <- plot_style_defaults()
  if (!is.list(x)) return(d)
  ch <- plot_style_choices()
  for (k in c("font", "theme", "grid", "legend", "palette", "fill", "accent"))
    if (isTRUE(x[[k]] %in% names(ch[[k]]))) d[[k]] <- x[[k]]
  sz <- suppressWarnings(as.numeric(x$size))
  if (length(sz) == 1 && !is.na(sz) && sz >= 6 && sz <= 24) d$size <- sz
  d
}

current_style <- function() clean_plot_style(getOption("comet.plot_style", plot_style_defaults()))

# Ejecuta expr con un estilo: tema, paletas y letra de los rótulos de los
# gráficos que se dibujen.
with_plot_style <- function(style, expr) {
  style <- clean_plot_style(style)
  pal <- style$palette
  old <- options(
    comet.plot_style = style,
    ggplot2.discrete.colour = function(...) palette_scale("colour", pal, ...),
    ggplot2.discrete.fill = function(...) palette_scale("fill", pal, ...))
  on.exit(options(old))
  restore <- set_text_defaults(style)
  on.exit(restore(), add = TRUE)
  expr
}

# Los rótulos dentro de los gráficos (geom_text, geom_label, annotate) usan la
# letra del estilo; si no, salían con la del sistema. Devuelve una función que
# deja los valores como estaban.
set_text_defaults <- function(style = current_style()) {
  family <- plot_family(style$font)
  geoms <- list(ggplot2::GeomText, ggplot2::GeomLabel)
  old <- lapply(geoms, function(g) g$default_aes)
  for (g in geoms) g$default_aes$family <- family
  function() for (i in seq_along(geoms)) geoms[[i]]$default_aes <- old[[i]]
}

# Tamaño (en mm, como el argumento size de geom_text) de un rótulo, a escala
# del tamaño de letra del estilo (11 puntos por defecto).
text_size <- function(size, style = current_style()) size * style$size / 11

# Escala discreta de una paleta (las secuenciales se reparten según el número de niveles).
palette_scale <- function(aesthetic, pal, ...) {
  f <- function(n) palette_values(pal, n)
  if (utils::packageVersion("ggplot2") >= "3.5.0") ggplot2::discrete_scale(aesthetic, palette = f, ...)
  else ggplot2::discrete_scale(aesthetic, paste0("comet_", pal), palette = f, ...)
}

style_fill <- function(style = current_style()) colour_hex(style$fill)
style_accent <- function(style = current_style()) colour_hex(style$accent)

# Tema de ggplot2 de un estilo.
comet_theme <- function(style = current_style(), base_size = NULL) {
  style <- clean_plot_style(style)
  size <- if (is.null(base_size)) style$size else base_size
  family <- plot_family(style$font)
  base <- switch(style$theme,
    minimal = ggplot2::theme_minimal(base_size = size, base_family = family),
    bw = ggplot2::theme_bw(base_size = size, base_family = family),
    light = ggplot2::theme_light(base_size = size, base_family = family),
    gray = ggplot2::theme_gray(base_size = size, base_family = family),
    ggplot2::theme_classic(base_size = size, base_family = family))
  th <- base + ggplot2::theme(
    legend.position = style$legend,
    legend.title = ggplot2::element_text(face = "plain"),
    plot.title = ggplot2::element_blank())
  if (style$theme == "apa") th <- th + ggplot2::theme(
    axis.text = ggplot2::element_text(colour = "black"),
    axis.line = ggplot2::element_line(colour = "black", linewidth = .4),
    axis.ticks = ggplot2::element_line(colour = "black", linewidth = .4),
    strip.background = ggplot2::element_blank(),
    strip.text = ggplot2::element_text(face = "bold"))
  grid_col <- if (style$theme == "gray") "white" else "grey88"
  th + switch(style$grid,
    none = ggplot2::theme(panel.grid.major = ggplot2::element_blank(), panel.grid.minor = ggplot2::element_blank()),
    major = ggplot2::theme(panel.grid.major = ggplot2::element_line(colour = grid_col, linewidth = .3),
                           panel.grid.minor = ggplot2::element_blank()),
    all = ggplot2::theme(panel.grid.major = ggplot2::element_line(colour = grid_col, linewidth = .3),
                         panel.grid.minor = ggplot2::element_line(colour = grid_col, linewidth = .15)))
}

#' Tema de ggplot2 de COMET
#'
#' El del estilo de los gráficos en uso (por defecto, APA: fondo blanco, sin
#' cuadrícula, ejes negros y letra sin serifa).
#' @param base_size Tamaño base de la letra (por defecto, el del estilo).
#' @export
theme_apa <- function(base_size = NULL) comet_theme(current_style(), base_size)

# Gráfico de muestra para la vista previa del estilo.
style_preview_plot <- function(style, lang = "es") {
  T <- function(es, en) if (lang == "es") es else en
  set.seed(1)
  g <- factor(rep(c("A", "B", "C"), each = 4), labels = paste(T("Grupo", "Group"), c("A", "B", "C")))
  df <- data.frame(t = rep(1:4, 3), g = g, y = c(3, 4, 5, 5.5, 2.5, 3, 4.2, 4.4, 2, 2.6, 2.9, 3.8))
  with_plot_style(style, {
    p <- ggplot2::ggplot(df, ggplot2::aes(.data$t, .data$y, colour = .data$g)) +
      ggplot2::geom_line(linewidth = .8) + ggplot2::geom_point(size = 2.2) +
      ggplot2::labs(x = T("Momento", "Time"), y = T("Puntuaci\u00f3n", "Score"), colour = NULL) + theme_apa()
    result_plot(p, width = 4.2, height = 2.8)
  })
}

# Etiquetas de geom_label() sin borde: el argumento cambia de nombre en ggplot2 3.5.
label_no_border <- function() {
  stats::setNames(list(0), if (utils::packageVersion("ggplot2") >= "3.5.0") "linewidth" else "label.size")
}
