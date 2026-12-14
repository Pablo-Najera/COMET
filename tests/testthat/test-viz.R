plots_of <- function(r) Filter(function(it) it$type == "plot", r$items)

test_that("todos los gr\u00e1ficos de Visualizaci\u00f3n est\u00e1n disponibles y dibujan", {
  ds <- example_dataset()
  cases <- list(
    viz_hist = list(vars = c("edad", "ansiedad_pre"), group = "grupo", curve_normal = TRUE, curve_density = TRUE),
    viz_density = list(vars = "ansiedad_pre", group = "grupo", rug = TRUE, mean_line = TRUE),
    viz_box = list(vars = c("ansiedad_pre", "ansiedad_post"), points = "all"),
    viz_violin = list(vars = "ansiedad_post", group = "grupo", fill_by = "sexo", show_points = TRUE),
    viz_dots = list(vars = "ansiedad_post", group = "grupo", fill_by = "sexo"),
    viz_ridge = list(var = "edad", group = "satisfaccion"),
    viz_qq = list(vars = "edad", group = "grupo", detrended = TRUE),
    viz_scatter = list(x = "ansiedad_pre", y = "ansiedad_post", group = "grupo", jitter = 30),
    viz_pairs = list(vars = c("edad", "ansiedad_pre", "ansiedad_post"), diag = "hist"),
    viz_corrheat = list(vars = c("apo1", "apo2", "apo3", "pro1"), order = "cluster", stars = TRUE, colours = "grey"),
    viz_density2d = list(x = "ansiedad_pre", y = "ansiedad_post", type = "bins"),
    viz_means = list(vars = c("ansiedad_pre", "ansiedad_post")),
    viz_interaction = list(vars = "ansiedad_post", x = "satisfaccion", group = "grupo", panel = "sexo"),
    viz_lollipop = list(category = "satisfaccion"),
    viz_profile = list(vars = c("apo1", "apo2", "apo3", "apo4"), group = "grupo", scale = "z", cases = TRUE),
    viz_bars = list(var = "satisfaccion", group = "grupo", labels = TRUE, scale = "percent"),
    viz_mosaic = list(x = "grupo", y = "satisfaccion"),
    viz_pie = list(var = "satisfaccion", labels = "both"),
    viz_lines = list(measures = c("ansiedad_pre", "ansiedad_post", "ansiedad_seguimiento"), group = "grupo"),
    viz_spaghetti = list(measures = c("apo1", "apo2", "apo3"), group = "grupo", facet = TRUE))
  ids <- vapply(list_analyses("visual"), `[[`, "", "id")
  expect_setequal(ids, names(cases))
  for (id in names(cases)) {
    expect_equal(get_analysis(id)$status, "available")
    r <- run_analysis(id, ds, cases[[id]])
    types <- vapply(r$items, `[[`, "", "type")
    msg <- paste(vapply(Filter(function(it) it$type == "error", r$items), `[[`, "", "text"), collapse = " ")
    expect_false(any(types == "error"), info = paste(id, msg))
    expect_gte(length(plots_of(r)), 1)
  }
})

test_that("t\u00edtulos, notas, tama\u00f1o y errores claros", {
  ds <- example_dataset()
  r <- run_analysis("viz_hist", ds, list(vars = c("edad", "ansiedad_pre"), viz_title = "Figura 1", viz_note = "Datos simulados.",
                                         viz_width = 20, viz_height = 10))
  pl <- plots_of(r)
  expect_equal(vapply(pl, `[[`, "", "title"), c("Figura 1: edad", "Figura 1: ansiedad_pre"))
  expect_match(pl[[1]]$note, "Datos simulados.", fixed = TRUE)
  expect_equal(pl[[1]]$width, 20 / 2.54)
  r1 <- run_analysis("viz_box", ds, list(vars = "edad", viz_title = "Edad"))
  expect_equal(plots_of(r1)[[1]]$title, "Edad")
  bad <- run_analysis("viz_pairs", ds, list(vars = "edad"))
  expect_equal(bad$items[[1]]$type, "error")
  expect_equal(parse_limits("0; 10"), c(0, 10))
  expect_equal(parse_limits("1,5; 3"), c(1.5, 3))
  expect_null(parse_limits("10; 0"))
  expect_null(parse_limits(""))
})

test_that("estilo: global, cambios de cada gr\u00e1fico y paletas", {
  st <- clean_plot_style(list(font = "serif", size = 14, palette = "tableau", theme = "nada", size2 = 3))
  expect_equal(st$font, "serif"); expect_equal(st$size, 14); expect_equal(st$palette, "tableau")
  expect_equal(st$theme, "apa")
  ctx <- list(settings = list(plot_style = list(palette = "grey", size = 12)))
  vs <- viz_style(list(st_palette = "global", st_size = "16", st_theme = "minimal"), ctx)
  expect_equal(vs$palette, "grey"); expect_equal(vs$size, 16); expect_equal(vs$theme, "minimal")
  expect_equal(palette_values("okabe", 2), c("#E69F00", "#56B4E9"))
  expect_length(palette_values("okabe", 10), 10)
  expect_equal(palette_values("okabe", 10)[9], "#E69F00")
  # La paleta del estilo llega a los colores de los grupos.
  df <- data.frame(x = 1:3, y = 1:3, g = c("a", "b", "c"))
  cols <- with_plot_style(list(palette = "dark2"), {
    b <- ggplot2::ggplot_build(ggplot2::ggplot(df, ggplot2::aes(.data$x, .data$y, colour = .data$g)) + ggplot2::geom_point())
    unique(b$data[[1]]$colour)
  })
  expect_equal(cols, palette_values("dark2", 3))
  th <- with_plot_style(list(font = "mono", size = 15, grid = "major"), theme_apa())
  expect_equal(th$text$family, "mono")
  expect_equal(th$text$size, 15)
  expect_s3_class(th$panel.grid.major, "element_line")
  # Ajustes recordados: el estilo se valida.
  expect_equal(clean_settings(list(plot_style = list(palette = "viridis", font = "x")))$plot_style$palette, "viridis")
  expect_equal(clean_settings(list(plot_style = list(font = "x")))$plot_style$font, plot_style_defaults()$font)
})

test_that("el estilo global se aplica a los gr\u00e1ficos de los an\u00e1lisis", {
  ds <- example_dataset()
  s <- modifyList(default_settings(), list(plot_style = list(theme = "bw", palette = "grey")))
  r <- run_analysis("descriptives", ds, list(vars = "edad", plot_hist = TRUE), settings = s)
  expect_equal(sum(vapply(r$items, `[[`, "", "type") == "plot"), 1)
  p <- style_preview_plot(list(palette = "viridis"))
  expect_equal(p$type, "plot")
})

test_that("los controles del estilo se dibujan en el panel de opciones", {
  html <- as.character(plot_style_controls(plot_style_defaults(), "es"))
  for (k in c("size", "theme", "grid", "legend", "palette", "fill", "accent"))
    expect_match(html, paste0("set_st_", k), fixed = TRUE)
  expect_match(html, "Estilo de los gr", fixed = TRUE)
  # La letra de los resultados y gr\u00e1ficos est\u00e1 con la del programa.
  sel <- as.character(font_select("set_st_font", "Letra", plot_style_choices()$font, "plex", "es"))
  expect_match(sel, '<option value="plex" selected>', fixed = TRUE)
  expect_match(sel, "Source Serif 4", fixed = TRUE)
})

test_that("Q-Q: banda simult\u00e1nea con la cobertura pedida", {
  n <- 40; g <- ts_band_level(n, .95)
  expect_lt(g, .05)
  i <- seq_len(n)
  set.seed(11)
  inside <- replicate(1000, {
    u <- sort(runif(n))
    all(u >= qbeta(g / 2, i, n - i + 1) & u <= qbeta(1 - g / 2, i, n - i + 1))
  })
  expect_equal(mean(inside), .95, tolerance = .03)
  ds <- example_dataset()
  r <- run_analysis("viz_qq", ds, list(vars = "edad", band_type = "simultaneous"))
  expect_match(Filter(function(it) it$type == "plot", r$items)[[1]]$note, "simult", fixed = TRUE)
})

test_that("l\u00edneas de medidas repetidas: barras intra-sujetos por defecto", {
  ds <- example_dataset()
  r <- run_analysis("viz_lines", ds, list(measures = c("ansiedad_pre", "ansiedad_post")))
  expect_match(Filter(function(it) it$type == "plot", r$items)[[1]]$note, "Cousineau-Morey", fixed = TRUE)
  r2 <- run_analysis("viz_lines", ds, list(measures = c("ansiedad_pre", "ansiedad_post"), error_within = "between"))
  expect_false(grepl("Cousineau", Filter(function(it) it$type == "plot", r2$items)[[1]]$note, fixed = TRUE))
})

test_that("los r\u00f3tulos de los gr\u00e1ficos usan la letra del estilo y se restauran", {
  before <- ggplot2::GeomText$default_aes$family
  st <- utils::modifyList(plot_style_defaults(), list(font = "sourceserif", size = 14))
  inside <- with_plot_style(st, list(ggplot2::GeomText$default_aes$family, ggplot2::GeomLabel$default_aes$family, text_size(3)))
  expect_equal(inside[[1]], plot_family("sourceserif"))
  expect_equal(inside[[2]], plot_family("sourceserif"))
  expect_equal(inside[[3]], 3 * 14 / 11)
  expect_identical(ggplot2::GeomText$default_aes$family, before)
})

test_that("los gr\u00e1ficos de los an\u00e1lisis no fijan colores propios: siguen la paleta y el relleno", {
  src <- unlist(lapply(file.path(testthat::test_path("..", "..", "R"),
                                 c("analysis_crosstabs.R", "analysis_frequencies.R", "analysis_items.R", "analysis_descriptives.R")),
                       function(f) if (file.exists(f)) readLines(f, warn = FALSE)))
  skip_if(!length(src), "Sin las fuentes del paquete")
  expect_false(any(grepl("gray.colors|#5f6670|#e6e8eb|fill = \"grey80\"", src)))
})

test_that("los subgrupos usan la paleta propia del gr\u00e1fico y, si no, la global", {
  ds <- example_dataset()
  fills <- NULL
  local_mocked_bindings(result_plot = function(plot, ...) {
    b <- ggplot2::ggplot_build(plot)
    fills <<- c(fills, toupper(unlist(lapply(b$data, function(d) c(d$fill, d$colour)))))
    structure(list(type = "plot", src = "", title = NULL, note = NULL, width = 6), class = "comet_item")
  })
  s <- default_settings(); s$plot_style <- utils::modifyList(plot_style_defaults(), list(palette = "dark2"))
  opts <- list(vars = "ansiedad_post", group = "grupo", fill_by = "sexo")
  for (id in c("viz_box", "viz_violin", "viz_dots")) {
    fills <- NULL
    run_analysis(id, ds, c(opts, st_palette = "tableau"), settings = s)
    expect_true(all(toupper(palette_values("tableau", 2)) %in% fills), info = id)
    fills <- NULL
    run_analysis(id, ds, opts, settings = s)
    expect_true(all(toupper(palette_values("dark2", 2)) %in% fills), info = id)
  }
  fills <- NULL
  run_analysis("viz_dots", ds, c(opts, dots_style = "dotplot"), settings = s)
  expect_true(all(toupper(palette_values("dark2", 2)) %in% fills))
  # ANOVA: las líneas separadas toman la paleta.
  fills <- NULL
  run_analysis("anova", ds, list(dv = "ansiedad_post", between = c("grupo", "sexo"), plot_means = TRUE,
                                 plot_x = "grupo", plot_lines = "sexo"), settings = s)
  expect_true(all(toupper(palette_values("dark2", 2)) %in% fills))
})
