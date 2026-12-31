# Modelos mixtos: tarjetas del panel ----------------------------------------------------------
#
# El servidor dibuja las tarjetas (una por nivel y una por agrupación cruzada)
# con la estructura que se detecta en los datos; cada control lleva el registro
# que cambia (data-k, data-a, data-b; ver R/mixed_design.R) y comet.js envía la
# lista de registros completa. Al cambiar algo, se vuelve a dibujar su
# contenido en el mismo sitio.

# Datos que se usarían en el análisis (con el filtro) para detectar la estructura.
mixed_ui_layout <- function(dataset, v) {
  used <- intersect(unique(c(v$dv, v$cluster, v$factors, v$covariates)), names(dataset$vars))
  d <- analysis_data(dataset)[used]
  if (filter_active(dataset)) { k <- tryCatch(filter_rows(dataset), error = function(e) NULL); if (!is.null(k)) d <- d[k, , drop = FALSE] }
  d <- d[stats::complete.cases(d), , drop = FALSE]
  preds <- intersect(unique(c(v$factors, v$covariates)), used)
  if (nrow(d) < 2) mixed_error("No hay casos con datos en todas las variables elegidas.", "There are no cases with data in all the selected variables.")
  mixed_layout(d, intersect(v$cluster, used), preds, v$design)
}

mixed_cards_ui <- function(dataset, v, lang) {
  tg <- htmltools::tags
  T <- function(es, en) if (lang == "es") es else en
  empty <- function(txt) tg$div(class = "cm-mx-empty", txt)
  if (is.null(dataset) || !length(v$cluster))
    return(empty(T("Elige arriba al menos una variable de agrupaci\u00f3n: aqu\u00ed aparecer\u00e1 una tarjeta por nivel.", "Choose at least one grouping variable above: a card per level will appear here.")))
  lay <- tryCatch(mixed_ui_layout(dataset, v), comet_mixed_error = function(e) e$text[[lang]], error = function(e) conditionMessage(e))
  if (is.character(lay)) return(tg$div(class = "cm-mx-note cm-mx-bad", lay))
  spec <- mixed_spec(lay, v, lang)
  des <- v$design
  attrs <- function(k, a, b = "") list(`data-k` = k, `data-a` = a, `data-b` = b)
  check <- function(k, a, b = "", on, text) tg$label(class = "cm-mx-check",
    do.call(tg$input, c(list(type = "checkbox", class = "form-check-input", checked = if (on) NA), attrs(k, a, b))), tg$span(text))
  pick <- function(k, a, choices, sel, label, b = "") tg$label(class = "cm-mx-pick", tg$span(label),
    do.call(tg$select, c(list(class = "form-select form-select-sm"), attrs(k, a, b),
      list(lapply(seq_along(choices), function(i) tg$option(value = names(choices)[i], selected = if (identical(names(choices)[i], sel)) NA, choices[[i]]))))))
  note <- function(..., act = NULL, act_label = NULL, act2 = NULL, act2_label = NULL) tg$div(class = "cm-mx-note", ...,
    if (!is.null(act)) tg$button(type = "button", class = "cm-mx-act", `data-set` = mixed_json(act), act_label),
    if (!is.null(act2)) tg$button(type = "button", class = "cm-mx-act", `data-set` = mixed_json(act2), act2_label))
  some <- function(x, n = 4) paste0(paste(utils::head(x, n), collapse = ", "), if (length(x) > n) "\u2026")
  clusters <- names(lay$groups)
  need <- unique(c(unlist(lapply(spec$random, function(r) unlist(r$slopes))),
                   unlist(lapply(spec$fixed, function(t) if (length(t$parts) > 1) t$parts))))
  raw_num <- names(Filter(function(x) x$numeric && x$center == "none", lay$vi))
  need <- intersect(need, raw_num)
  level_choices <- function() stats::setNames(as.list(c(T("Observaci\u00f3n", "Observation"), clusters)), c("", clusters))
  # Una VI: nivel, centrado y lo que explica.
  vi_ui <- function(x, g) {
    V <- lay$vi[[x]]
    cen <- if (V$numeric) {
      by <- names(lay$groups)[match(V$slopes, names(lay$groups))]
      ch <- c(list(none = T("Sin centrar", "Not centered"), grand = T("En la media general", "At the grand mean")),
              if (length(by)) stats::setNames(lapply(by, function(b) T(paste("En la media de", b), paste("At the mean of", b))), paste0("group:", by)))
      sel <- if (V$center == "group") paste0("group:", V$by) else V$center
      list(pick("center", x, ch, sel, T("Centrar", "Center")),
           if (V$center == "group") check("means", x, on = V$means, text = T(sprintf("A\u00f1adir la media de %s como predictor", V$by), sprintf("Add the mean of %s as a predictor", V$by))))
    }
    low <- if (nzchar(g)) mixed_lower(lay, g) else character(0)
    on_mod <- function(b) any(vapply(spec$fixed, function(t) length(t$parts) == 2 && setequal(t$parts, c(x, b)), TRUE))
    tg$div(class = "cm-mx-vi",
      tg$div(class = "cm-mx-vi-head", tg$span(class = "cm-mx-chip", x), pick("level", x, level_choices(), V$level, T("Nivel", "Level"))),
      if (!is.null(V$near)) note(T(sprintf("%s cambia dentro de %d de los grupos de %s (%s). \u00bfHay un error en los datos?", x, length(V$near$who), V$near$group, some(V$near$who)),
                                   sprintf("%s changes within %d of the groups of %s (%s). Is there an error in the data?", x, length(V$near$who), V$near$group, some(V$near$who)))),
      cen,
      if (nzchar(g)) htmltools::tagList(
        check("main", x, on = x %in% names(spec$fixed), text = T("Explica la intersecci\u00f3n", "Explains the intercept")),
        lapply(low, function(b) check("mod", x, b, on = on_mod(b), text = T(paste("Explica la pendiente de", b), paste("Explains the slope of", b)))),
        { fixed_slope <- Filter(function(b) on_mod(b) && !isTRUE(mixed_get(des, "slope", g, b)), low)
          if (length(fixed_slope)) note(T(sprintf("Conviene que la pendiente de %s sea aleatoria en %s si se quiere explicar.", some(fixed_slope), g), sprintf("The slope of %s should be random in %s if it is to be explained.", some(fixed_slope), g)),
            act = lapply(fixed_slope, function(b) mixed_rec("slope", g, TRUE, b)), act_label = T("Hacerla aleatoria", "Make it random")) }))
  }
  vis_of <- function(g) names(Filter(function(x) identical(x$level, g), lay$vi))
  card <- function(g) {
    G <- lay$groups[[g]]; k <- match(g, rev(lay$chain))
    title <- if (is.na(k)) T("Agrupaci\u00f3n cruzada", "Crossed grouping") else sprintf(T("Nivel %d", "Level %d"), k + 1L)
    slopes <- mixed_slope_terms(lay, g, as.character(v$interactions))
    on <- Filter(function(t) isTRUE(mixed_get(des, "slope", g, t)), slopes)
    int <- isTRUE(mixed_get(des, "int", g, default = TRUE))
    others <- union(G$can, G$parent)
    rel <- c(stats::setNames(list(T("No est\u00e1 anidada", "Not nested")), ""), if (length(others)) stats::setNames(lapply(others, function(b) T(paste("Dentro de", b), paste("Within", b))), others))
    tg$section(class = paste("cm-mx-card", if (is.na(k)) "is-crossed"),
      tg$header(tg$span(class = "cm-mx-level", title), tg$strong(g), tg$span(class = "cm-mx-n", T(sprintf("%s grupos", format_number(G$n, 0, lang)), sprintf("%s groups", format_number(G$n, 0, lang))))),
      if (length(others)) pick("in", g, rel, G$parent %||% "", T("Relaci\u00f3n", "Relation")),
      if (length(G$ask)) note(T(sprintf("Los mismos valores de %s aparecen en varios grupos de %s. \u00bfSon los mismos (agrupaciones cruzadas) o solo se repite el identificador (anidada)?", g, G$ask),
                                sprintf("The same values of %s appear in several groups of %s. Are they the same (crossed groupings) or is only the identifier repeated (nested)?", g, G$ask)),
        act = list(mixed_rec("in", g, "")), act_label = T("Son los mismos", "They are the same"),
        act2 = list(mixed_rec("in", g, G$ask)), act2_label = T(sprintf("Se repite: est\u00e1 dentro de %s", G$ask), sprintf("It is repeated: it is within %s", G$ask))),
      if (!is.null(G$near)) note(T(sprintf("%s est\u00e1 anidada en %s salvo en %d casos (%s). \u00bfHay un error en los datos?", g, G$near$other, length(G$near$who), some(G$near$who)),
                                   sprintf("%s is nested in %s except in %d cases (%s). Is there an error in the data?", g, G$near$other, length(G$near$who), some(G$near$who)))),
      tg$div(class = "cm-mx-sub", T("Efectos aleatorios", "Random effects")),
      check("int", g, on = int, text = T("Intersecciones", "Intercepts")),
      lapply(slopes, function(t) check("slope", g, t, on = t %in% on, text = T(paste("Pendiente de", t), paste("Slope of", t)))),
      if (length(on) && (int || length(on) > 1)) check("cor", g, on = isTRUE(mixed_get(des, "cor", g, default = TRUE)), text = T("Correlaciones entre ellos", "Correlations between them")),
      if (length(slopes) && !length(on)) tg$div(class = "cm-mx-hint", T("Las pendientes sin marcar se suponen iguales en todos los grupos.", "Unselected slopes are assumed equal in all groups.")),
      if (length(vis_of(g))) htmltools::tagList(tg$div(class = "cm-mx-sub", T("VI de este nivel", "IVs at this level")), lapply(vis_of(g), vi_ui, g = g)))
  }
  fam <- mixed_family(v, lang)
  eq <- if (length(v$dv)) mixed_equations(lay, spec, fam, v$dv, lang)
  all_num <- names(Filter(function(x) x$numeric, lay$vi))
  htmltools::tagList(
    if (all(vapply(lay$groups, function(G) G$n == lay$n, TRUE))) tg$div(class = "cm-mx-note cm-mx-bad",
      T("Cada grupo tiene una sola fila. Este an\u00e1lisis necesita una fila por observaci\u00f3n; si las medidas est\u00e1n en columnas, hay que pasarlas a filas.",
        "Each group has a single row. This analysis needs one row per observation; if the measures are in columns, they must be turned into rows."),
      tg$button(type = "button", class = "cm-mx-act", `data-open` = "restructure", T("Reestructurar\u2026", "Restructure\u2026"))),
    lapply(c(lay$chain, NULL), card),
    tg$section(class = "cm-mx-card", tg$header(tg$span(class = "cm-mx-level", T("Nivel 1", "Level 1")), tg$strong(T("observaci\u00f3n", "observation")), tg$span(class = "cm-mx-n", T(sprintf("%s filas", format_number(lay$n, 0, lang)), sprintf("%s rows", format_number(lay$n, 0, lang))))),
      if (length(vis_of(""))) htmltools::tagList(tg$div(class = "cm-mx-sub", T("VI de este nivel", "IVs at this level")), lapply(vis_of(""), vi_ui, g = "")) else
        tg$div(class = "cm-mx-hint", if (length(lay$vi)) T("Ninguna VI es de este nivel.", "No IV is at this level.") else T("Sin VI: es el modelo nulo, que da la correlaci\u00f3n intraclase.", "No IVs: this is the null model, which gives the intraclass correlation."))),
    lapply(lay$crossed, card),
    if (length(all_num) > 1) tg$div(class = "cm-mx-all", tg$span(T("Centrar todas:", "Center all:")),
      tg$button(type = "button", class = "cm-mx-act", `data-set` = mixed_json(lapply(all_num, function(x) mixed_rec("center", x, "grand"))), T("en la media general", "at the grand mean")),
      tg$button(type = "button", class = "cm-mx-act", `data-set` = mixed_json(lapply(all_num, function(x) mixed_rec("center", x, "none"))), T("sin centrar", "not centered"))),
    if (length(need)) note(T(sprintf("Con pendientes aleatorias o interacciones conviene centrar %s: si no, la varianza de las intersecciones y los efectos principales se refieren al valor 0 de la VI.", some(need)),
                             sprintf("With random slopes or interactions it is advisable to center %s: otherwise, the intercept variance and the main effects refer to the value 0 of the IV.", some(need))),
      act = lapply(need, function(x) mixed_rec("center", x, "grand")), act_label = T("Centrar en la media general", "Center at the grand mean")),
    if (!is.null(eq)) tg$div(class = "cm-mx-eq", tg$div(class = "cm-mx-sub", T("Modelo", "Model")),
      lapply(eq$levels, function(l) tg$div(tg$span(class = "cm-mx-eq-level", l$title), lapply(l$text, function(t) tg$div(class = "cm-mx-eq-line", markup(t))))),
      tg$div(if (!is.null(eq$levels)) tg$span(class = "cm-mx-eq-level", T("Combinado", "Combined")), tg$div(class = "cm-mx-eq-line", markup(eq$combined)))))
}

# Tipo de VD que se propone al elegir la variable.
mixed_suggest_type <- function(dataset, dv) {
  if (is.null(dataset) || length(dv) != 1) return(NULL)
  x <- analysis_data(dataset)[[dv]]; x <- x[!is.na(x)]
  if (!length(x)) return(NULL)
  if (length(unique(x)) == 2) return("binary")
  if (is.numeric(x) && all(x >= 0 & x <= 1) && any(x != round(x))) return("proportion")
  "continuous"
}
