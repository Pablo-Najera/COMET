# Análisis de ítems -------------------------------------------------------------------------
#
# Ítems dicotómicos (0/1), politómicos (tipo Likert) o de opción múltiple con
# clave de respuestas. Estadísticos de cada ítem (dificultad o media, DT,
# correlación ítem-resto, índice D, α si se elimina), análisis de
# distractores y estadísticos de la prueba. Con subescalas, lo que depende de
# la puntuación (ítem-resto, D, α si se elimina) se calcula dentro de la
# subescala del ítem.
#
# Fórmulas y referencias:
# - Dificultad: proporción de aciertos (p). Ítem-resto: correlación de
#   Pearson del ítem con la suma del resto de ítems de su (sub)escala.
# - Índice de discriminación D: diferencia entre las medias (proporciones de
#   acierto) del 27 % de los casos con puntuación más alta y del 27 % con
#   puntuación más baja (Kelley, 1939); en los politómicos se divide por la
#   amplitud de la escala de respuesta (máximo − mínimo).
# - Distractores: proporción que elige cada opción en el total y en los
#   grupos extremos, y correlación de elegirla con la puntuación en el resto.
# - Opción múltiple: las omisiones puntúan 0.

analysis_items <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "items", menu = "psychometrics", order = 1,
    title = L("An\u00e1lisis de \u00edtems", "Item analysis"),
    keywords = kw(c("dificultad", "discriminacion", "correlacion item-total", "item-resto", "distractores", "clave de respuestas",
                    "opcion multiple", "examen", "indice d", "subescalas", "likert"),
                  c("difficulty", "discrimination", "item-total correlation", "item-rest", "distractors", "answer key",
                    "multiple choice", "exam", "d index", "subscales", "likert")),
    options = list(
      opt_section("variables",
        opt_variables("items", L("\u00cdtems", "Items"), measures = c("continuous", "ordinal", "nominal"))),
      opt_section("initial",
        opt_choice("type", L("Tipo de \u00edtems", "Item type"),
                   list(likert = L("Polit\u00f3micos (tipo Likert)", "Polytomous (Likert-type)"),
                        dichotomous = L("Dicot\u00f3micos (0 = error, 1 = acierto)", "Dichotomous (0 = incorrect, 1 = correct)"),
                        multiple = L("Opci\u00f3n m\u00faltiple con clave", "Multiple choice with key"))),
        opt_text("key", L("Clave de respuestas", "Answer key"), placeholder = L("B; C; A; D", "B; C; A; D"),
                 help = L("Respuesta correcta de cada \u00edtem, en el orden de los \u00edtems, separadas por punto y coma.",
                          "Correct answer to each item, in the order of the items, separated by semicolons.")),
        psy_subscales_option(L),
        psy_reverse_options(L)[[1]], psy_reverse_options(L)[[2]], psy_reverse_options(L)[[3]],
        opt_report()),
      opt_section("custom", label = L("Estad\u00edsticos", "Statistics"),
        opt_group(L("De los \u00edtems", "Items"),
          opt_checkbox("difficulty", L("Dificultad (*p*) o media", "Difficulty (*p*) or mean"), TRUE),
          opt_checkbox("sd", L("Desviaci\u00f3n t\u00edpica", "Standard deviation"), TRUE),
          opt_checkbox("item_rest", L("Correlaci\u00f3n \u00edtem-resto", "Item-rest correlation"), TRUE),
          opt_checkbox("d_index", L("\u00cdndice de discriminaci\u00f3n *D*", "Discrimination index *D*"), TRUE),
          opt_checkbox("alpha_drop", L("\u03b1 si se elimina el \u00edtem", "\u03b1 if item dropped"), TRUE),
          opt_checkbox("distractors", L("An\u00e1lisis de distractores (opci\u00f3n m\u00faltiple)", "Distractor analysis (multiple choice)"), TRUE)),
        opt_group(L("De la prueba", "Test"),
          opt_checkbox("test_stats", L("Estad\u00edsticos de la prueba", "Test statistics"), TRUE))),
      opt_section("plots",
        opt_checkbox("plot_total", L("Distribuci\u00f3n de las puntuaciones", "Score distribution"), FALSE),
        opt_checkbox("plot_items", L("Dificultad y discriminaci\u00f3n de los \u00edtems", "Item difficulty and discrimination"), FALSE)),
      opt_section("save",
        opt_checkbox("save_total", L("Puntuaci\u00f3n total (y de cada subescala)", "Total score (and of each subscale)"), FALSE))
    ),
    run = run_items
  )
}

run_items <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals, lead = TRUE) format_number(x, d, lang, leading_zero = lead)
  items <- options$items
  type <- options$type
  if (length(items) < 2) return(results(error_message(T("Elige al menos dos \u00edtems.", "Choose at least two items."))))
  sc <- check_subscales(options$subscales, items, lang)
  if (!is.null(sc$error)) return(results(error_message(sc$error)))
  notes_n <- character(0)
  n_all <- nrow(data)

  # Puntuaciones de los ítems -------------------------------------------------------
  if (type == "multiple") {
    key <- trimws(strsplit(options$key, ";", fixed = TRUE)[[1]])
    key <- key[nzchar(key)]
    if (length(key) != length(items))
      return(results(error_message(T(
        sprintf("La clave debe tener una respuesta por \u00edtem (%d), separadas por punto y coma; tiene %d.", length(items), length(key)),
        sprintf("The key must have one answer per item (%d), separated by semicolons; it has %d.", length(items), length(key))))))
    resp <- lapply(items, function(v) { x <- as.character(data[[v]]); x <- trimws(x); x })
    names(resp) <- items
    X <- vapply(seq_along(items), function(j) as.numeric(!is.na(resp[[j]]) & toupper(resp[[j]]) == toupper(key[j])), numeric(n_all))
    if (is.null(dim(X))) X <- matrix(X, nrow = n_all)
    colnames(X) <- items
    keep <- rowSums(!is.na(as.data.frame(resp))) > 0
    if (any(!keep)) notes_n <- c(notes_n, T(sprintf("Se excluyen %d casos sin ninguna respuesta.", sum(!keep)),
                                            sprintf("%d cases with no answers are excluded.", sum(!keep))))
    X <- X[keep, , drop = FALSE]
    resp <- lapply(resp, function(x) x[keep])
    rng <- c(0, 1)
    omitted <- sum(is.na(unlist(resp)))
    if (omitted) notes_n <- c(notes_n, T("Las omisiones punt\u00faan 0.", "Omissions score 0."))
  } else {
    X <- item_matrix(data, items, ctx$dataset)
    cc <- stats::complete.cases(X)
    if (any(!cc)) notes_n <- c(notes_n, T(sprintf("Se excluyen %d casos con alg\u00fan valor perdido.", sum(!cc)),
                                          sprintf("%d cases with any missing value are excluded.", sum(!cc))))
    keep <- cc
    X <- X[cc, , drop = FALSE]
    if (type == "dichotomous" && !all(X %in% c(0, 1)))
      return(results(error_message(T("Los \u00edtems dicot\u00f3micos deben estar codificados con 0 (error) y 1 (acierto).",
                                     "Dichotomous items must be coded 0 (incorrect) and 1 (correct)."))))
    rng <- if (type == "dichotomous") c(0, 1) else scale_range(X, options$scale_min, options$scale_max)
    if (length(options$reversed)) X <- reverse_items(X, options$reversed, rng[1], rng[2])
  }
  n <- nrow(X)
  if (n < 3) return(results(error_message(T("No hay suficientes casos completos.", "There are not enough complete cases."))))

  # Estadísticos de los ítems (lo que depende de la puntuación, por subescala) ------
  st <- data.frame(item = item_label(items, sc), mean = colMeans(X), sd = apply(X, 2, stats::sd),
                   rest = NA_real_, d = NA_real_, adrop = NA_real_, stringsAsFactors = FALSE)
  rownames(st) <- items
  groups <- list()
  for (sub in sc$subs) {
    Xs <- X[, sub$items, drop = FALSE]
    tot <- rowSums(Xs)
    st[sub$items, "rest"] <- item_rest(Xs)
    eg <- extreme_groups(tot)
    groups[[length(groups) + 1]] <- eg
    st[sub$items, "d"] <- (colMeans(Xs[eg$high, , drop = FALSE]) - colMeans(Xs[eg$low, , drop = FALSE])) / diff(rng)
    st[sub$items, "adrop"] <- alpha_drop(stats::cov(Xs))
  }
  dich <- type != "likert"
  cols <- c(list(res_col("item", T("\u00cdtem", "Item"), "text")),
            if (isTRUE(options$difficulty)) list(res_col("mean", if (dich) T("Dificultad (*p*)", "Difficulty (*p*)") else "*M*",
                                                         if (dich) "number_nolead" else "number")),
            if (isTRUE(options$sd)) list(res_col("sd", T("*DT*", "*SD*"), "number")),
            if (isTRUE(options$item_rest)) list(res_col("rest", T("*r* \u00edtem-resto", "Item-rest *r*"), "number_nolead")),
            if (isTRUE(options$d_index)) list(res_col("d", "*D*", "number_nolead")),
            if (isTRUE(options$alpha_drop)) list(res_col("adrop", T("\u03b1 si se elimina", "\u03b1 if dropped"), "number_nolead")))
  out <- list()
  if (length(cols) > 1) {
    tab <- st
    attr(tab, "values") <- st
    within <- if (sc$multi) T(" dentro de su subescala", " within its subscale") else ""
    out[[length(out) + 1]] <- result_table(tab, cols, title = T("Estad\u00edsticos de los \u00edtems", "Item statistics"), notes = c(
      subscale_note(sc, lang),
      T(sprintf("*N* = %d.", n), sprintf("*N* = %d.", n)), notes_n,
      if (length(options$reversed) && type != "multiple") T(paste0("\u00cdtems invertidos: ", paste(options$reversed, collapse = ", "), "."),
                                                            paste0("Reversed items: ", paste(options$reversed, collapse = ", "), ".")),
      if (type == "multiple") T("Puntuaci\u00f3n de cada \u00edtem: 1 = acierto, 0 = error u omisi\u00f3n.", "Item score: 1 = correct, 0 = incorrect or omitted."),
      if (isTRUE(options$item_rest) || isTRUE(options$alpha_drop))
        T(paste0("La correlaci\u00f3n \u00edtem-resto y \u03b1 si se elimina se calculan", within, "."),
          paste0("Item-rest correlations and \u03b1 if dropped are computed", within, ".")),
      if (isTRUE(options$d_index))
        T(paste0("*D*: diferencia entre ", if (dich) "las proporciones de acierto" else "las medias",
                 " del 27 % de los casos con puntuaci\u00f3n m\u00e1s alta y m\u00e1s baja", if (sc$multi) " en su subescala" else "",
                 if (!dich) sprintf(", dividida por la amplitud de la escala de respuesta (%s\u2013%s)", fnum(rng[1], 0), fnum(rng[2], 0)), "."),
          paste0("*D*: difference between the ", if (dich) "proportions correct" else "means",
                 " of the 27% of cases with the highest and lowest scores", if (sc$multi) " on its subscale" else "",
                 if (!dich) sprintf(", divided by the range of the response scale (%s\u2013%s)", fnum(rng[1], 0), fnum(rng[2], 0)), "."))
    ))
  }

  # Distractores ---------------------------------------------------------------------
  if (type == "multiple" && isTRUE(options$distractors)) {
    rows <- list()
    for (j in seq_along(items)) {
      v <- items[j]
      sub <- Filter(function(su) v %in% su$items, sc$subs)[[1]]
      eg <- groups[[match(sub$letter, vapply(sc$subs, `[[`, "", "letter"))]]
      rest <- rowSums(X[, setdiff(sub$items, v), drop = FALSE])
      r <- resp[[j]]
      opts <- sort(unique(r[!is.na(r)]))
      opts <- c(opts, if (anyNA(r)) NA)
      for (o in seq_along(opts)) {
        ch <- if (is.na(opts[o])) is.na(r) else (!is.na(r) & r == opts[o])
        rows[[length(rows) + 1]] <- data.frame(
          item = if (o == 1) st$item[j] else "", option = if (is.na(opts[o])) T("Omisi\u00f3n", "Omitted") else opts[o],
          key = if (!is.na(opts[o]) && toupper(opts[o]) == toupper(key[j])) "\u2713" else "",
          prop = mean(ch), high = mean(ch[eg$high]), low = mean(ch[eg$low]),
          r = if (stats::sd(ch) > 0 && stats::sd(rest) > 0) stats::cor(as.numeric(ch), rest) else NA_real_,
          stringsAsFactors = FALSE)
      }
    }
    dt <- do.call(rbind, rows)
    attr(dt, "values") <- dt
    out[[length(out) + 1]] <- result_table(dt, list(
      res_col("item", T("\u00cdtem", "Item"), "text"), res_col("option", T("Opci\u00f3n", "Option"), "text"),
      res_col("key", T("Clave", "Key"), "text"), res_col("prop", T("Proporci\u00f3n", "Proportion"), "number_nolead"),
      res_col("high", T("Grupo superior", "Upper group"), "number_nolead"), res_col("low", T("Grupo inferior", "Lower group"), "number_nolead"),
      res_col("r", T("*r* con el resto", "*r* with rest"), "number_nolead")),
      title = T("An\u00e1lisis de distractores", "Distractor analysis"),
      notes = c(subscale_note(sc, lang),
                T("Grupos superior e inferior: 27 % de los casos con puntuaci\u00f3n m\u00e1s alta y m\u00e1s baja. *r* con el resto: correlaci\u00f3n entre elegir la opci\u00f3n (1/0) y la puntuaci\u00f3n en el resto de \u00edtems.",
                  "Upper and lower groups: 27% of cases with the highest and lowest scores. *r* with rest: correlation between choosing the option (1/0) and the score on the remaining items.")))
  }

  # Estadísticos de la prueba ------------------------------------------------------------
  scales <- lapply(sc$subs, function(su) list(name = if (sc$multi) paste0(su$name, " (", su$letter, ")") else T("Total", "Total"),
                                              items = su$items))
  if (sc$multi) scales[[length(scales) + 1]] <- list(name = T("Total", "Total"), items = items)
  ts <- do.call(rbind, lapply(scales, function(sl) {
    tot <- rowSums(X[, sl$items, drop = FALSE])
    data.frame(scale = sl$name, k = length(sl$items), n = n, mean = mean(tot), sd = stats::sd(tot), min = min(tot), max = max(tot),
               alpha = rel_alpha(stats::cov(X[, sl$items, drop = FALSE])), stringsAsFactors = FALSE)
  }))
  report <- vapply(seq_len(nrow(ts)), function(i) paste0(
    if (nrow(ts) > 1) paste0(sub(" \\([a-z]\\)$", "", ts$scale[i]), ": ") else "",
    "*M* = ", fnum(ts$mean[i]), T(", *DT* = ", ", *SD* = "), fnum(ts$sd[i]),
    ", \u03b1 = ", fnum(ts$alpha[i], lead = FALSE), "."), "")
  if (isTRUE(options$test_stats)) {
    attr(ts, "values") <- ts
    mm_fmt <- if (all(X == round(X))) "integer" else "number"
    out[[length(out) + 1]] <- result_table(ts, list(
      res_col("scale", T("Escala", "Scale"), "text"), res_col("k", T("\u00cdtems", "Items"), "integer"), res_col("n", "*N*", "integer"),
      res_col("mean", "*M*", "number"), res_col("sd", T("*DT*", "*SD*"), "number"),
      res_col("min", T("M\u00edn.", "Min."), mm_fmt), res_col("max", T("M\u00e1x.", "Max."), mm_fmt),
      res_col("alpha", if (dich) "\u03b1 (KR-20)" else "\u03b1", "number_nolead")),
      title = T("Estad\u00edsticos de la prueba", "Test statistics"),
      notes = c(T("Puntuaci\u00f3n: suma de los \u00edtems.", "Score: sum of the items."),
                if (dich) T("Con \u00edtems dicot\u00f3micos, \u03b1 coincide con KR-20.", "With dichotomous items, \u03b1 equals KR-20.")))
  }
  out[[length(out) + 1]] <- apa_report(report)

  # Gráficos ---------------------------------------------------------------------------
  if (isTRUE(options$plot_total)) {
    df <- do.call(rbind, lapply(scales, function(sl) data.frame(scale = sl$name, total = rowSums(X[, sl$items, drop = FALSE]))))
    df$scale <- factor(df$scale, levels = vapply(scales, `[[`, "", "name"))
    bw <- max(1, diff(range(df$total)) / 20)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$total)) +
      ggplot2::geom_histogram(binwidth = if (dich) 1 else bw, fill = "grey80", colour = "black", linewidth = .3) +
      ggplot2::scale_x_continuous(labels = axis_labels(lang)) +
      ggplot2::labs(x = T("Puntuaci\u00f3n", "Score"), y = T("Frecuencia", "Frequency")) + theme_apa()
    if (length(scales) > 1) p <- p + ggplot2::facet_wrap(ggplot2::vars(.data$scale), scales = "free")
    out[[length(out) + 1]] <- result_plot(p, title = T("Distribuci\u00f3n de las puntuaciones", "Score distribution"),
                                          width = if (length(scales) > 1) 7 else 5.5, height = if (length(scales) > 2) 5 else 3.6)
  }
  if (isTRUE(options$plot_items)) {
    df <- data.frame(item = items, x = st$mean, y = st$rest)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y, label = .data$item)) +
      ggplot2::geom_hline(yintercept = 0, colour = "grey60") +
      ggplot2::geom_point(shape = 21, fill = "white", size = 2.4) +
      ggplot2::geom_text(vjust = -0.9, size = 3) +
      ggplot2::scale_x_continuous(labels = axis_labels(lang), limits = if (dich) c(0, 1) else NULL,
                                  expand = ggplot2::expansion(mult = .08)) +
      ggplot2::scale_y_continuous(labels = axis_labels(lang), expand = ggplot2::expansion(mult = .12)) +
      ggplot2::labs(x = if (dich) T("Dificultad (p)", "Difficulty (p)") else T("Media", "Mean"),
                    y = T("Correlaci\u00f3n \u00edtem-resto", "Item-rest correlation")) + theme_apa()
    out[[length(out) + 1]] <- result_plot(p, title = T("Dificultad y discriminaci\u00f3n de los \u00edtems", "Item difficulty and discrimination"),
                                          width = 5.5, height = 4)
  }

  # Guardar ------------------------------------------------------------------------------
  save <- NULL
  if (isTRUE(options$save_total)) {
    full <- function(v) { o <- rep(NA_real_, n_all); o[keep] <- v; o }
    if (sc$multi) for (su in sc$subs) {
      save[[paste0("punt_", save_name(su$name))]] <- list(values = full(rowSums(X[, su$items, drop = FALSE])), measure = "continuous",
        label = T(paste0("Puntuaci\u00f3n en ", su$name, " (an\u00e1lisis de \u00edtems)"), paste0("Score on ", su$name, " (item analysis)")))
    }
    save[["punt_total"]] <- list(values = full(rowSums(X)), measure = "continuous",
                                 label = T("Puntuaci\u00f3n total (an\u00e1lisis de \u00edtems)", "Total score (item analysis)"))
  }
  do.call(results, c(out, list(save = save)))
}
