test_that("cada grupo del men\u00fa y cada bot\u00f3n de la cinta tiene su icono SVG", {
  for (g in names(menu_groups())) expect_false(is.null(icon_svg(menu_icon(g))), info = g)
  for (n in c("database", "sigma", "presentation-chart", "book-open", "gear-six", "list", "file", "folder-open",
              "floppy-disk", "tray-arrow-down", "export", "book-open-text", "file-plus", "columns-plus-right",
              "rows-plus-bottom", "arrow-counter-clockwise", "arrow-clockwise", "chat-text", "tag", "function", "swap", "funnel", "signpost", "list-bullets", "caret-up"))
    expect_false(is.null(icon_svg(n)), info = n)
  # Iconos propios de ANOVA, regresión, TRI y CDM: distintos entre sí.
  own <- vapply(c("anova", "regression", "irt", "cdm"), menu_icon, "")
  expect_equal(unname(own), c("boxplots", "regression", "irt-curve", "cdm-bars"))
  # Sin repetir icono entre grupos del menú.
  icons <- vapply(names(menu_groups()), menu_icon, "")
  expect_false(anyDuplicated(icons) > 0)
  # Un grupo desconocido (extensión) recibe uno genérico.
  expect_match(as.character(cm_icon("no-existe")), "<svg", fixed = TRUE)
  expect_match(as.character(cm_icon("sigma")), "aria-hidden=\"true\"", fixed = TRUE)
})

test_that("letras: las incluidas se registran para los gr\u00e1ficos y tienen equivalente gen\u00e9rico", {
  dir <- system.file("app", "www", "vendor", "fonts", package = "comet")
  expect_true(all(file.exists(file.path(dir, c("IBMPlexSans-Regular.ttf", "SourceSerif4-Regular.ttf")))))
  register_comet_fonts()
  if (isTRUE(getOption("comet.fonts_registered"))) {
    expect_equal(plot_family("plex"), "IBM Plex Sans")
    expect_equal(plot_family("sourceserif"), "Source Serif 4")
    reg <- systemfonts::registry_fonts()$family
    expect_true(all(c("IBM Plex Sans", "Source Serif 4") %in% reg))
  }
  old <- options(comet.fonts_registered = FALSE)
  expect_equal(plot_family("plex"), "sans")
  expect_equal(plot_family("sourceserif"), "serif")
  options(old)
  expect_equal(plot_family("Georgia"), "Georgia")
  expect_equal(plot_style_defaults()$font, "plex")
  expect_true(all(c("plex", "atkinson", "source", "system") %in% names(ui_font_choices())))
  expect_equal(default_settings()$ui_font, "plex")
  # Un gráfico se dibuja con la letra incluida.
  p <- with_plot_style(list(font = "sourceserif"), ggplot2::ggplot(data.frame(x = 1:3), ggplot2::aes(x, x)) + ggplot2::geom_point())
  f <- tempfile(fileext = ".png")
  expect_silent(ggplot2::ggsave(f, p, device = ragg::agg_png, width = 3, height = 2, dpi = 72))
  expect_true(file.exists(f))
})

test_that("la lista de variables est\u00e1 siempre visible y solo muestra los nombres", {
  ds <- example_dataset()
  html <- as.character(variable_list_ui(ds, "es"))
  expect_false(grepl("cm-varlist-toggle", html, fixed = TRUE))
  expect_false(grepl("cm-varlist-label", html, fixed = TRUE))
  expect_match(html, "class=\"cm-varlist\"", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("class=\"cm-varlist-name\"", html))), length(ds$vars))
  # La lista a la izquierda y las cajas a la derecha, en su propia columna.
  a <- get_analysis("anova")
  sec <- Filter(function(o) identical(o$type, "section") && identical(o$kind, "variables"), a$options)[[1]]
  h <- as.character(comet:::build_option_ui(sec, "a1", default_options(a), ds, "es"))
  expect_match(h, "cm-opt-variables-block has-varlist", fixed = TRUE)
  expect_match(h, "cm-opt-variables-boxes", fixed = TRUE)
})

test_that("lista de variables y cajas con el mismo ancho; panel replegable", {
  css <- paste(readLines(system.file("app/www/comet.css", package = "comet"), warn = FALSE), collapse = "\n")
  expect_match(css, ".cm-options { flex: 0 0 460px; max-width: 60%; }", fixed = TRUE)
  expect_match(css, "has-varlist { grid-template-columns: minmax(0, 1fr) minmax(0, 1fr);", fixed = TRUE)
  expect_match(css, "@container cm-opts (max-width: 329px)", fixed = TRUE)
  expect_match(css, ".cm-options.is-folded { flex: 0 0 58px !important;", fixed = TRUE)
  ui <- as.character(comet:::app_ui())
  expect_match(ui, "options-analysis-3", fixed = TRUE)
  js <- paste(readLines(system.file("app/www/comet.js", package = "comet"), warn = FALSE), collapse = "\n")
  expect_match(js, "comet-options-folded", fixed = TRUE)
  for (l in c("es", "en")) {
    expect_true(nzchar(tr("analysis.fold", l)))
    expect_true(nzchar(tr("analysis.unfold", l)))
  }
  # Cada grupo del men\u00fa tiene su icono para la franja replegada.
  for (a in list_analyses()) expect_false(identical(menu_icon(a$menu %||% ""), "puzzle-piece"), info = a$id)
})

test_that("ANOVA: los factores entre-sujetos van antes que los intra-sujetos", {
  a <- get_analysis("anova")
  sec <- Filter(function(o) identical(o$type, "section") && identical(o$kind, "variables"), a$options)[[1]]
  ids <- vapply(sec$options, function(o) o$id %||% "", "")
  expect_equal(ids[ids %in% c("dv", "between", "within", "covariates")], c("dv", "between", "within", "covariates"))
})

test_that("todas las secciones de opciones salen plegadas, salvo Variables", {
  n <- 0
  for (a in list_analyses()) for (s in a$options) if (identical(s$type, "section")) {
    n <- n + 1
    expect_equal(isTRUE(s$open), identical(s$kind, "variables"), info = paste(a$id, localize(s$label, "es")))
  }
  expect_gt(n, 50)
})

test_that("datos de ejemplo: escala de bienestar con estructura bifactor", {
  ds <- example_dataset()
  items <- c(paste0("bie_emo", 1:4), paste0("bie_soc", 1:4), paste0("bie_psi", 1:4))
  expect_true(all(items %in% names(ds$data)))
  expect_true(all(nzchar(vapply(items, function(v) ds$vars[[v]]$label %||% "", ""))))
  expect_equal(sum(is.na(ds$data[items])), 1)
  # Las variables anteriores no cambian (la primera fila, como antes).
  expect_equal(ds$data$ansiedad_pre[1:3], c(41.1, 57.9, 42.1))
  expect_equal(ncol(ds$data), 38)
  # El AFC bifactor converge y ajusta bien.
  m <- paste("G =~", paste(items, collapse = " + "), "\n",
             "E =~", paste(items[1:4], collapse = " + "), "\n",
             "S =~", paste(items[5:8], collapse = " + "), "\n",
             "P =~", paste(items[9:12], collapse = " + "))
  f <- lavaan::cfa(m, ds$data, orthogonal = TRUE, std.lv = TRUE, missing = "fiml")
  expect_true(lavaan::lavInspect(f, "converged"))
  expect_gt(lavaan::fitMeasures(f, "cfi"), .95)
})

test_that("tema claro u oscuro: ajuste guardado, validado y con sus variables de color", {
  expect_equal(default_settings()$ui_theme, "light")
  expect_equal(clean_settings(list(ui_theme = "dark"))$ui_theme, "dark")
  expect_null(clean_settings(list(ui_theme = "azul"))$ui_theme)
  expect_true("ui_theme" %in% names(stored_settings(default_settings())))
  css <- paste(readLines(system.file("app/www/comet.css", package = "comet"), warn = FALSE), collapse = "\n")
  expect_match(css, "html[data-bs-theme=\"dark\"] {", fixed = TRUE)
  # Fuera de :root y del tema oscuro, los fondos blancos usan la variable.
  body <- sub("(?s)^.*?:root \\{.*?\\}", "", sub("(?s)/\\* Tema oscuro.*$", "", css, perl = TRUE), perl = TRUE)
  expect_false(grepl("background(-color)?:\\s*#fff\\b", body, perl = TRUE))
  for (l in c("es", "en")) expect_true(all(nzchar(c(tr("settings.ui_theme", l), tr("settings.theme_light", l), tr("settings.theme_dark", l)))))
  js <- paste(readLines(system.file("app/www/comet.js", package = "comet"), warn = FALSE), collapse = "\n")
  expect_match(js, "data-bs-theme", fixed = TRUE)
  # SEM: botón Estimar en el diagrama.
  expect_match(js, "cm-sem-estimate", fixed = TRUE)
})

test_that("desplegables de selecci\u00f3n: la lista no se mueve ni crece al elegir", {
  css <- paste(readLines(system.file("app/www/comet.css", package = "comet"), warn = FALSE), collapse = "\n")
  js <- paste(readLines(system.file("app/www/comet.js", package = "comet"), warn = FALSE), collapse = "\n")
  # La lista se queda donde se abri\u00f3 y no se le a\u00f1ade relleno.
  expect_match(js, "S.prototype.positionDropdown = function", fixed = TRUE)
  expect_match(js, "self.$dropdown.css({ top: top })", fixed = TRUE)
  expect_false(grepl("el.style.paddingBottom = pad", js, fixed = TRUE))
  # La caja tiene el mismo relleno con variables elegidas o sin ellas.
  expect_match(css, ".cm-opt .selectize-control.multi .selectize-input.has-items { padding: 5px 8px; min-height: 38px; }", fixed = TRUE)
  # Las opciones elegidas se leen (texto oscuro sobre el fondo claro).
  expect_match(css, ".selectize-dropdown .option.selected { background: var(--cm-hi-soft, #fff4d6); color: var(--cm-text, #1f2933); }", fixed = TRUE)
})
