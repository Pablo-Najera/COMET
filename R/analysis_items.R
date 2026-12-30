# Análisis de ítems y escalas --------------------------------------------------------------
#
# Un único análisis para los ítems y las escalas (antes, "Análisis de ítems"
# y "Análisis de fiabilidad"): estadísticos de cada ítem, estadísticos de la
# escala y de cada subescala, coeficientes de fiabilidad, distractores (opción
# múltiple) y, en exámenes de opción múltiple, la nota corregida por azar.
# Con subescalas, lo que depende de la puntuación (ítem-resto, D, α y ω si se
# elimina) se calcula dentro de la subescala del ítem.
#
# Fórmulas y referencias (las de fiabilidad, en psychometrics.R):
# - Dificultad: proporción de aciertos (p), sin corregir por azar.
# - Ítem-resto: correlación del ítem con la suma del resto de ítems de su
#   (sub)escala.
# - Índice D (Kelley, 1939): media (proporción de aciertos) del 27 % de los
#   casos con puntuación más alta menos la del 27 % con puntuación más baja
#   (empates en el límite con peso fraccional, sin depender del orden);
#   en los politómicos, dividida por la amplitud de la escala de respuesta.
# - Distractores: proporción que elige cada opción en el total y en los
#   grupos extremos, y correlación de elegirla con la puntuación en el resto.
# - Nota de examen: aciertos − errores / (k − 1), con k opciones de
#   respuesta (las omisiones no restan); nota = máximo × corregida / número
#   de preguntas. Las notas negativas se mantienen.

analysis_items <- function() {
  L <- function(es, en) list(es = es, en = en)
  comet_analysis(
    id = "items", menu = "psychometrics", order = 1,
    title = L("An\u00e1lisis de \u00edtems y escalas", "Item and scale analysis"),
    keywords = kw(c("dificultad", "discriminacion", "correlacion item-total", "item-resto", "distractores", "clave de respuestas",
                    "opcion multiple", "examen", "nota", "correccion del azar", "aciertos", "errores", "indice d", "subescalas",
                    "likert", "fiabilidad", "alfa de cronbach", "omega de mcdonald", "consistencia interna", "kr-20", "dos mitades",
                    "spearman-brown", "guttman", "lambda 2", "lambda 6", "alfa ordinal", "alfa estratificado",
                    "si se elimina el item", "escala", "cuestionario", "test"),
                  c("difficulty", "discrimination", "item-total correlation", "item-rest", "distractors", "answer key",
                    "multiple choice", "exam", "grade", "correction for guessing", "formula scoring", "d index", "subscales",
                    "likert", "reliability", "cronbach's alpha", "mcdonald's omega", "internal consistency", "kr-20", "split-half",
                    "spearman-brown", "guttman", "lambda 2", "lambda 6", "ordinal alpha", "stratified alpha", "if item dropped",
                    "scale", "questionnaire", "test")),
    options = list(
      opt_section("variables",
        opt_variables("items", L("\u00cdtems", "Items"), measures = c("continuous", "ordinal", "nominal"))),
      opt_section("initial",
        opt_choice("type", L("Tipo de \u00edtems", "Item type"),
                   list(likert = L("Polit\u00f3micos (tipo Likert)", "Polytomous (Likert-type)"),
                        dichotomous = L("Dicot\u00f3micos (0 = error, 1 = acierto)", "Dichotomous (0 = incorrect, 1 = correct)"),
                        multiple = L("Opci\u00f3n m\u00faltiple con clave", "Multiple choice with key"))),
        opt_text("key", L("Clave de respuestas", "Answer key"), placeholder = L("B; C; A; D", "B; C; A; D"),
                 help = L("Solo con opci\u00f3n m\u00faltiple: respuesta correcta de cada \u00edtem, en el orden de los \u00edtems, separadas por punto y coma.",
                          "Multiple choice only: correct answer to each item, in the order of the items, separated by semicolons.")),
        psy_subscales_option(L),
        psy_reverse_options(L)[[1]], psy_reverse_options(L)[[2]], psy_reverse_options(L)[[3]],
        opt_number("ci_level", L("Nivel de confianza (%)", "Confidence level (%)"), 95, min = 50, max = 99.9, step = 1),
        opt_report()),
      opt_section("custom", label = L("Estad\u00edsticos de los \u00edtems", "Item statistics"),
        opt_checkbox("difficulty", L("Dificultad (*p*) o media", "Difficulty (*p*) or mean"), TRUE),
        opt_checkbox("sd", L("Desviaci\u00f3n t\u00edpica", "Standard deviation"), TRUE),
        opt_checkbox("cat_props", L("Proporci\u00f3n de cada categor\u00eda de respuesta", "Proportion of each response category"), FALSE),
        opt_checkbox("item_rest", L("Correlaci\u00f3n \u00edtem-resto", "Item-rest correlation"), TRUE),
        opt_checkbox("d_index", L("\u00cdndice de discriminaci\u00f3n *D*", "Discrimination index *D*"), FALSE),
        opt_checkbox("alpha_drop", L("\u03b1 si se elimina el \u00edtem", "\u03b1 if item dropped"), TRUE),
        opt_checkbox("omega_drop", L("\u03c9 si se elimina el \u00edtem", "\u03c9 if item dropped"), FALSE),
        opt_checkbox("distractors", L("An\u00e1lisis de distractores (opci\u00f3n m\u00faltiple)", "Distractor analysis (multiple choice)"), TRUE)),
      opt_section("custom", label = L("Estad\u00edsticos de la escala", "Scale statistics"),
        opt_checkbox("scale_stats", L("Descriptivos de la puntuaci\u00f3n (*M*, *DT*, m\u00edn., m\u00e1x.)",
                                      "Score descriptives (*M*, *SD*, min., max.)"), TRUE),
        opt_group(L("Fiabilidad", "Reliability"),
          opt_checkbox("alpha", L("\u03b1 de Cronbach", "Cronbach's \u03b1"), TRUE),
          opt_checkbox("alpha_ci", L("IC de \u03b1 (Feldt)", "CI for \u03b1 (Feldt)"), TRUE),
          opt_checkbox("omega", L("\u03c9 de McDonald", "McDonald's \u03c9"), TRUE),
          opt_choice("omega_method", L("Estimaci\u00f3n de \u03c9", "Estimation of \u03c9"),
                     list(cfa = L("AFC de un factor (ML)", "One-factor CFA (ML)"), minres = L("M\u00ednimos residuos (minres)", "Minimum residual (minres)")),
                     help = L(paste("AFC: con la escala original de los \u00edtems, la misma puntuaci\u00f3n a la que se refiere \u03b1.",
                                    "Minres: con los \u00edtems tipificados, como jamovi."),
                              paste("CFA: on the items' original scale, the same score \u03b1 refers to.",
                                    "Minres: with standardized items, as in jamovi.")),
                     show_if = function(v) isTRUE(v$omega) || isTRUE(v$omega_drop)),
          opt_checkbox("alpha_ord", L("\u03b1 ordinal", "Ordinal \u03b1"), FALSE,
                       help = L("Fiabilidad de las variables latentes supuestas tras los \u00edtems, no de la puntuaci\u00f3n observada (Chalmers, 2018).",
                                "Reliability of the latent variables assumed behind the items, not of the observed score (Chalmers, 2018).")),
          opt_checkbox("kr20", L("KR-20 (\u00edtems dicot\u00f3micos)", "KR-20 (dichotomous items)"), FALSE),
          opt_checkbox("lambda2", L("\u03bb~2~ de Guttman", "Guttman's \u03bb~2~"), FALSE),
          opt_checkbox("lambda6", L("\u03bb~6~ de Guttman", "Guttman's \u03bb~6~"), FALSE),
          opt_checkbox("split", L("Dos mitades", "Split-half"), FALSE),
          opt_checkbox("mean_r", L("Correlaci\u00f3n media entre \u00edtems", "Mean inter-item correlation"), FALSE))),
      opt_section("custom", label = L("Nota de examen", "Exam grade"),
        opt_checkbox("exam", L("Calcular la nota del examen", "Compute the exam grade"), FALSE,
                     help = L(paste("Solo para ex\u00e1menes de opci\u00f3n m\u00faltiple con clave (no para cuestionarios de rendimiento t\u00edpico).",
                                    "Cada error resta 1 / (opciones \u2212 1) para corregir los aciertos por azar; las omisiones no restan."),
                              paste("Only for multiple-choice exams with a key (not for typical-performance questionnaires).",
                                    "Each error subtracts 1 / (options \u2212 1) to correct for guessing; omissions do not subtract."))),
        opt_number("n_options", L("Opciones de respuesta por pregunta", "Response options per item"), NA, min = 2, max = 26, step = 1,
                   help = L("En blanco: el mayor n\u00famero de opciones distintas elegidas en una pregunta.",
                            "Blank: the largest number of distinct options chosen in an item.")),
        opt_number("grade_max", L("Nota m\u00e1xima", "Maximum grade"), 10, min = 1, max = 1000, step = 1)),
      opt_section("plots",
        opt_checkbox("plot_total", L("Distribuci\u00f3n de las puntuaciones", "Score distribution"), FALSE),
        opt_checkbox("plot_items", L("Dificultad y discriminaci\u00f3n de los \u00edtems", "Item difficulty and discrimination"), FALSE)),
      opt_section("save",
        opt_checkbox("save_total", L("Puntuaci\u00f3n total (y de cada subescala)", "Total score (and of each subscale)"), FALSE),
        opt_checkbox("save_exam", L("Nota del examen (aciertos, errores, omisiones, puntuaci\u00f3n corregida y nota)",
                                    "Exam grade (correct, errors, omissions, corrected score and grade)"), FALSE))
    ),
    run = run_items,
    conditions = list(
      key = function(v) v$type == "multiple",
      reversed = function(v) v$type != "multiple",
      scale_min = function(v) v$type == "likert",
      scale_max = function(v) v$type == "likert",
      distractors = function(v) v$type == "multiple",
      kr20 = function(v) v$type != "likert",
      alpha_ci = function(v) isTRUE(v$alpha),
      exam = function(v) v$type == "multiple",
      n_options = function(v) v$type == "multiple" && isTRUE(v$exam),
      grade_max = function(v) v$type == "multiple" && isTRUE(v$exam),
      save_exam = function(v) v$type == "multiple" && isTRUE(v$exam))
  )
}

# Nota de examen: aciertos, errores y omisiones de cada caso a partir de las
# respuestas (lista de vectores de texto) y la clave.
exam_scores <- function(resp, key, k, grade_max) {
  n <- length(resp[[1]])
  hit <- matrix(vapply(seq_along(resp), function(j) !is.na(resp[[j]]) & toupper(resp[[j]]) == toupper(key[j]), logical(n)), nrow = n)
  omit <- matrix(vapply(resp, is.na, logical(n)), nrow = n)
  a <- rowSums(hit); o <- rowSums(omit); e <- length(resp) - a - o
  corrected <- a - e / (k - 1)
  data.frame(correct = a, errors = e, omitted = o, corrected = corrected, grade = grade_max * corrected / length(resp))
}

# Aviso sobre el rango de la escala de respuesta (para invertir ítems y D).
range_notes <- function(X, lo, hi, reversed, lang) {
  T <- function(es, en) if (lang == "es") es else en
  f <- function(x) format_number(x, if (all(x == round(x))) 0 else 2, lang)
  obs <- range(X, na.rm = TRUE)
  if (is.finite(lo) || is.finite(hi)) {
    rlo <- if (is.finite(lo)) lo else obs[1]; rhi <- if (is.finite(hi)) hi else obs[2]
    bad <- colnames(X)[apply(X, 2, function(x) any(x < rlo | x > rhi, na.rm = TRUE))]
    if (length(bad)) return(T(
      paste0("Hay respuestas fuera del rango indicado (", f(rlo), "\u2013", f(rhi), ") en: ", paste(bad, collapse = ", "), "."),
      paste0("There are responses outside the given range (", f(rlo), "\u2013", f(rhi), ") in: ", paste(bad, collapse = ", "), ".")))
    if (obs[1] > rlo || obs[2] < rhi) return(T(
      paste0("Las respuestas observadas (", f(obs[1]), "\u2013", f(obs[2]), ") no cubren todo el rango indicado (", f(rlo), "\u2013", f(rhi), ")."),
      paste0("Observed responses (", f(obs[1]), "\u2013", f(obs[2]), ") do not cover the whole given range (", f(rlo), "\u2013", f(rhi), ").")))
  } else if (length(reversed)) {
    return(T(
      paste0("Los \u00edtems se invierten con el m\u00ednimo y el m\u00e1ximo observados (", f(obs[1]), "\u2013", f(obs[2]),
             "); ind\u00edcalos si la escala de respuesta es m\u00e1s amplia."),
      paste0("Items are reversed with the observed minimum and maximum (", f(obs[1]), "\u2013", f(obs[2]),
             "); specify them if the response scale is wider.")))
  }
  character(0)
}

run_items <- function(data, options, ctx) {
  lang <- ctx$lang; s <- ctx$settings
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals, lead = TRUE) format_number(x, d, lang, leading_zero = lead)
  items <- options$items
  type <- options$type
  if (length(items) < 2) return(results(error_message(T("Elige al menos dos \u00edtems.", "Choose at least two items."))))
  sc <- check_subscales(options$subscales, items, lang)
  om <- options$omega_method %||% "cfa"
  if (!is.null(sc$error)) return(results(error_message(sc$error)))
  level <- options$ci_level / 100
  lvl_txt <- level_text(options$ci_level, lang)
  notes_n <- character(0)
  n_all <- nrow(data)

  # Puntuaciones de los ítems -------------------------------------------------------
  exam <- NULL
  if (type == "multiple") {
    key <- trimws(strsplit(options$key, ";", fixed = TRUE)[[1]])
    key <- key[nzchar(key)]
    if (length(key) != length(items))
      return(results(error_message(T(
        sprintf("La clave debe tener una respuesta por \u00edtem (%d), separadas por punto y coma; tiene %d.", length(items), length(key)),
        sprintf("The key must have one answer per item (%d), separated by semicolons; it has %d.", length(items), length(key))))))
    resp <- lapply(items, function(v) { x <- trimws(as.character(data[[v]])); x[!is.na(x) & !nzchar(x)] <- NA; x })
    names(resp) <- items
    keep <- Reduce(`|`, lapply(resp, function(x) !is.na(x)))
    if (any(!keep)) notes_n <- c(notes_n, T(sprintf("Se excluyen %d casos sin ninguna respuesta.", sum(!keep)),
                                            sprintf("%d cases with no answers are excluded.", sum(!keep))))
    resp <- lapply(resp, function(x) x[keep])
    X <- matrix(vapply(seq_along(items), function(j) as.numeric(!is.na(resp[[j]]) & toupper(resp[[j]]) == toupper(key[j])),
                       numeric(sum(keep))), ncol = length(items))
    colnames(X) <- items
    raw <- resp
    rng <- c(0, 1)
    if (any(vapply(resp, anyNA, TRUE))) notes_n <- c(notes_n, T("Las omisiones punt\u00faan 0.", "Omissions score 0."))
    if (isTRUE(options$exam)) {
      k <- options$n_options
      if (!is.finite(k)) k <- max(vapply(resp, function(x) length(unique(x[!is.na(x)])), 0))
      k <- max(2, k)
      exam <- exam_scores(resp, key, k, options$grade_max)
      attr(exam, "k") <- k
    }
  } else {
    X <- item_matrix(data, items, ctx$dataset)
    keep <- stats::complete.cases(X)
    if (any(!keep)) notes_n <- c(notes_n, T(sprintf("Se excluyen %d casos con alg\u00fan valor perdido.", sum(!keep)),
                                            sprintf("%d cases with any missing value are excluded.", sum(!keep))))
    X <- X[keep, , drop = FALSE]
    raw <- lapply(items, function(v) { x <- data[[v]][keep]; if (is.factor(x)) as.character(x) else x })
    names(raw) <- items
    if (type == "dichotomous" && !all(X %in% c(0, 1)))
      return(results(error_message(T("Los \u00edtems dicot\u00f3micos deben estar codificados con 0 (error) y 1 (acierto).",
                                     "Dichotomous items must be coded 0 (incorrect) and 1 (correct)."))))
    if (type == "likert") notes_n <- c(notes_n, range_notes(X, options$scale_min, options$scale_max, options$reversed, lang))
    rng <- if (type == "dichotomous") c(0, 1) else scale_range(X, options$scale_min, options$scale_max)
    if (length(options$reversed)) X <- reverse_matrix(X, options$reversed, rng[1], rng[2])
  }
  n <- nrow(X)
  if (n < 3) return(results(error_message(T("No hay suficientes casos.", "There are not enough cases."))))
  dich <- type != "likert"
  zero_var <- items[apply(X, 2, stats::sd) == 0]
  out <- list(); report <- character(0)

  # Estadísticos de los ítems (lo que depende de la puntuación, por subescala) ------
  # Una fila por ítem; un ítem de varias subescalas tiene una fila por cada
  # una (con su letra), con lo que depende de la puntuación en esa subescala.
  memb <- do.call(rbind, lapply(items, function(v) {
    ss <- which(vapply(sc$subs, function(su) v %in% su$items, TRUE))
    data.frame(item = v, sub = ss, stringsAsFactors = FALSE)
  }))
  lab <- if (sc$multi) paste0(memb$item, "^", vapply(memb$sub, function(i) sc$subs[[i]]$letter, ""), "^") else memb$item
  st <- data.frame(item = lab, mean = colMeans(X)[memb$item], sd = apply(X, 2, stats::sd)[memb$item],
                   rest = NA_real_, d = NA_real_, adrop = NA_real_, odrop = NA_real_, stringsAsFactors = FALSE)
  rownames(st) <- ifelse(memb$item %in% memb$item[duplicated(memb$item)], lab, memb$item)
  groups <- list()
  for (si in seq_along(sc$subs)) {
    sub <- sc$subs[[si]]
    Xs <- X[, sub$items, drop = FALSE]
    eg <- extreme_groups(rowSums(Xs))
    groups[[if (nzchar(sub$letter)) sub$letter else "all"]] <- eg
    rows <- which(memb$sub == si)
    pos <- match(memb$item[rows], sub$items)
    st$rest[rows] <- item_rest(Xs)[pos]
    st$d[rows] <- ((group_mean(Xs, eg$high) - group_mean(Xs, eg$low)) / diff(rng))[pos]
    st$adrop[rows] <- alpha_drop(stats::cov(Xs))[pos]
    if (isTRUE(options$omega_drop)) st$odrop[rows] <- cached("omega_drop", list(Xs, om), omega_drop(Xs, om))[pos]
  }
  # Proporción de cada categoría de respuesta (respuestas originales).
  cat_cols <- list(); cat_note <- NULL
  if (isTRUE(options$cat_props)) {
    lv <- lapply(items, function(v) if (is.factor(data[[v]])) levels(data[[v]]) else NULL)
    vals <- unlist(lapply(raw, function(x) x[!is.na(x)]))
    cats <- if (all(vapply(lv, is.null, TRUE))) {
      if (is.numeric(vals)) as.character(sort(unique(vals))) else sort(unique(as.character(vals)))
    } else unique(unlist(lv))
    if (length(cats) > 12) {
      cat_note <- T("No se muestran las proporciones de cada categor\u00eda: hay m\u00e1s de 12 respuestas distintas.",
                    "Category proportions are not shown: there are more than 12 distinct responses.")
    } else {
      for (j in seq_along(cats)) {
        st[[paste0("cat", j)]] <- vapply(raw, function(x) mean(!is.na(x) & as.character(x) == cats[j]), 0)[match(memb$item, items)]
        cat_cols[[j]] <- res_col(paste0("cat", j), cats[j], "number_nolead")
      }
      if (any(vapply(raw, anyNA, TRUE))) {
        st$cat_na <- vapply(raw, function(x) mean(is.na(x)), 0)[match(memb$item, items)]
        cat_cols[[length(cat_cols) + 1]] <- res_col("cat_na", T("Omisi\u00f3n", "Omitted"), "number_nolead")
      }
      cat_note <- T(paste0("Proporci\u00f3n de respuestas en cada categor\u00eda (", paste(cats, collapse = ", "), ")",
                           if (type != "multiple" && length(options$reversed)) ", con las respuestas originales (sin invertir)" else "", "."),
                    paste0("Proportion of responses in each category (", paste(cats, collapse = ", "), ")",
                           if (type != "multiple" && length(options$reversed)) ", with the original (unreversed) responses" else "", "."))
    }
  }
  cols <- c(list(res_col("item", T("\u00cdtem", "Item"), "text")),
            if (isTRUE(options$difficulty)) list(res_col("mean", if (dich) T("Dificultad (*p*)", "Difficulty (*p*)") else "*M*",
                                                         if (dich) "number_nolead" else "number")),
            if (isTRUE(options$sd)) list(res_col("sd", T("*DT*", "*SD*"), "number")),
            cat_cols,
            if (isTRUE(options$item_rest)) list(res_col("rest", T("*r* \u00edtem-resto", "Item-rest *r*"), "number_nolead")),
            if (isTRUE(options$d_index)) list(res_col("d", "*D*", "number_nolead")),
            if (isTRUE(options$alpha_drop)) list(res_col("adrop", T("\u03b1 si se elimina", "\u03b1 if dropped"), "number_nolead")),
            if (isTRUE(options$omega_drop)) list(res_col("odrop", T("\u03c9 si se elimina", "\u03c9 if dropped"), "number_nolead")))
  if (length(cols) > 1) {
    tab <- st
    attr(tab, "values") <- st
    within <- if (sc$multi) T(" dentro de su subescala", " within its subscale") else ""
    out[[length(out) + 1]] <- result_table(tab, cols, title = T("Estad\u00edsticos de los \u00edtems", "Item statistics"), notes = c(
      subscale_note(sc, lang),
      sprintf("*N* = %d.", n), notes_n,
      if (length(options$reversed) && type != "multiple") T(paste0("\u00cdtems invertidos: ", paste(options$reversed, collapse = ", "), "."),
                                                            paste0("Reversed items: ", paste(options$reversed, collapse = ", "), ".")),
      if (type == "multiple") T("Puntuaci\u00f3n de cada \u00edtem: 1 = acierto, 0 = error u omisi\u00f3n.", "Item score: 1 = correct, 0 = incorrect or omitted."),
      cat_note,
      if (isTRUE(options$item_rest) || isTRUE(options$alpha_drop) || isTRUE(options$omega_drop))
        T(paste0("La correlaci\u00f3n \u00edtem-resto y los coeficientes si se elimina el \u00edtem se calculan", within, "."),
          paste0("Item-rest correlations and coefficients if the item is dropped are computed", within, ".")),
      if (isTRUE(options$omega_drop) && any(vapply(sc$subs, function(su) length(su$items) <= 3, TRUE)))
        T("\u03c9 si se elimina necesita al menos cuatro \u00edtems en la escala.", "\u03c9 if dropped needs at least four items in the scale."),
      if (isTRUE(options$d_index))
        T(paste0("*D*: diferencia entre ", if (dich) "las proporciones de acierto" else "las medias",
                 " del 27 % de los casos con puntuaci\u00f3n m\u00e1s alta y m\u00e1s baja", if (sc$multi) " en su subescala" else "",
                 if (!dich) sprintf(", dividida por la amplitud de la escala de respuesta (%s\u2013%s)", fnum(rng[1], 0), fnum(rng[2], 0)),
                 ". Los casos empatados en el l\u00edmite del 27 % entran con el mismo peso fraccional."),
          paste0("*D*: difference between the ", if (dich) "proportions correct" else "means",
                 " of the 27% of cases with the highest and lowest scores", if (sc$multi) " on its subscale" else "",
                 if (!dich) sprintf(", divided by the range of the response scale (%s\u2013%s)", fnum(rng[1], 0), fnum(rng[2], 0)),
                 ". Cases tied at the 27% limit enter with the same fractional weight.")),
      if (length(zero_var)) T(paste0("Sin variabilidad (todas las respuestas iguales): ", paste(zero_var, collapse = ", "), "."),
                              paste0("No variability (all responses equal): ", paste(zero_var, collapse = ", "), "."))
    ))
  }

  # Distractores ---------------------------------------------------------------------
  if (type == "multiple" && isTRUE(options$distractors)) {
    rows <- list()
    for (j in seq_along(items)) {
      v <- items[j]
      sub <- Filter(function(su) v %in% su$items, sc$subs)[[1]]
      eg <- groups[[if (nzchar(sub$letter)) sub$letter else "all"]]
      rest <- rowSums(X[, setdiff(sub$items, v), drop = FALSE])
      r <- resp[[j]]
      opts <- sort(unique(r[!is.na(r)]))
      opts <- c(opts, if (anyNA(r)) NA)
      for (o in seq_along(opts)) {
        ch <- if (is.na(opts[o])) is.na(r) else (!is.na(r) & r == opts[o])
        rows[[length(rows) + 1]] <- data.frame(
          item = if (o == 1) item_label(v, sc) else "", option = if (is.na(opts[o])) T("Omisi\u00f3n", "Omitted") else opts[o],
          key = if (!is.na(opts[o]) && toupper(opts[o]) == toupper(key[j])) "\u2713" else "",
          prop = mean(ch), high = group_mean(ch, eg$high), low = group_mean(ch, eg$low),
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

  # Escalas: la total o cada subescala y la total --------------------------------------
  scales <- lapply(sc$subs, function(su) list(name = if (sc$multi) paste0(su$name, " (", su$letter, ")") else T("Total", "Total"),
                                              short = if (sc$multi) su$name else T("Total", "Total"), items = su$items))
  if (sc$multi) scales[[length(scales) + 1]] <- list(name = T("Total", "Total"), short = T("Total", "Total"), items = items, total = TRUE)

  # Una sola tabla con los descriptivos de la puntuación y los coeficientes de
  # fiabilidad de cada escala.
  ts <- do.call(rbind, lapply(scales, function(sl) {
    tot <- rowSums(X[, sl$items, drop = FALSE])
    data.frame(scale = sl$name, k = length(sl$items), n = n, mean = mean(tot), sd = stats::sd(tot), min = min(tot), max = max(tot),
               stringsAsFactors = FALSE)
  }))
  scale_cols <- list(); scale_notes <- character(0)
  if (isTRUE(options$scale_stats)) {
    mm_fmt <- if (all(X == round(X))) "integer" else "number"
    scale_cols <- list(res_col("mean", "*M*", "number"), res_col("sd", T("*DT*", "*SD*"), "number"),
                       res_col("min", T("M\u00edn.", "Min."), mm_fmt), res_col("max", T("M\u00e1x.", "Max."), mm_fmt))
    scale_notes <- c(T(paste0("Puntuaci\u00f3n: suma de los \u00edtems", if (type == "multiple") " (n\u00famero de aciertos)" else "", "."),
                       paste0("Score: sum of the items", if (type == "multiple") " (number correct)" else "", ".")),
                     if (length(options$reversed) && type != "multiple") T("Con los \u00edtems inversos invertidos.", "With reversed items reversed."))
    report <- c(report, vapply(seq_len(nrow(ts)), function(i) paste0(
      if (nrow(ts) > 1) paste0(scales[[i]]$short, ": ") else "", "*M* = ", fnum(ts$mean[i]), T(", *DT* = ", ", *SD* = "), fnum(ts$sd[i]), "."), ""))
  }

  # Fiabilidad -----------------------------------------------------------------------------
  rel_on <- any(vapply(c("alpha", "omega", "alpha_ord", "kr20", "lambda2", "lambda6", "split", "mean_r"),
                       function(o) isTRUE(options[[o]]), TRUE))
  if (rel_on && length(zero_var)) {
    out[[length(out) + 1]] <- note(T("No se calcula la fiabilidad porque alg\u00fan \u00edtem no var\u00eda.",
                                     "Reliability is not computed because some item has no variance."))
  } else if (rel_on) {
    ord_fail <- FALSE
    rows <- lapply(scales, function(sl) {
      Xs <- X[, sl$items, drop = FALSE]
      S <- stats::cov(Xs)
      k <- ncol(Xs)
      a <- rel_alpha(S)
      ci <- feldt_ci(a, n, k, level)
      sp <- rel_split(Xs)
      ao <- if (isTRUE(options$alpha_ord)) cached("alpha_ord", Xs, rel_alpha_ordinal(Xs)) else NA_real_
      if (isTRUE(options$alpha_ord) && is.na(ao)) ord_fail <<- TRUE
      strat <- NA_real_
      # El \u03b1 estratificado supone subescalas sin \u00edtems comunes.
      if (isTRUE(sl$total) && !length(sc$shared)) {
        err <- sum(vapply(sc$subs, function(su) { Ss <- stats::cov(X[, su$items, drop = FALSE]); sum(Ss) * (1 - rel_alpha(Ss)) }, 0))
        strat <- 1 - err / sum(S)
      }
      data.frame(scale = sl$name, k = k, alpha = a, low = ci[1], high = ci[2],
                 omega = if (isTRUE(options$omega) && !isTRUE(sl$total)) cached("omega", list(Xs, om), rel_omega(Xs, om)) else NA_real_,
                 alpha_ord = ao, kr20 = if (all(Xs %in% c(0, 1))) a else NA_real_,
                 lambda2 = rel_lambda2(S), lambda6 = rel_lambda6(S), split_r = sp[["r"]], split_sb = sp[["sb"]],
                 split_g = sp[["guttman"]], mean_r = rel_mean_r(Xs), strat = strat, stringsAsFactors = FALSE)
    })
    rt <- do.call(rbind, rows)
    rt$alpha_txt <- lapply(seq_len(nrow(rt)), function(i)
      format_est_ci(rt$alpha[i], if (isTRUE(options$alpha_ci)) rt$low[i] else NA, if (isTRUE(options$alpha_ci)) rt$high[i] else NA,
                    s$decimals, lang, leading_zero = FALSE))
    all01 <- all(X %in% c(0, 1))
    show_kr20 <- isTRUE(options$kr20) && all01
    rcols <- c(if (isTRUE(options$alpha)) list(res_col("alpha_txt", if (isTRUE(options$alpha_ci)) T(sprintf("\u03b1 [IC %s %%]", lvl_txt), sprintf("\u03b1 [%s%% CI]", lvl_txt)) else "\u03b1", "number_nolead")),
               if (sc$multi && isTRUE(options$alpha) && !length(sc$shared)) list(res_col("strat", T("\u03b1 estratificado", "Stratified \u03b1"), "number_nolead")),
               if (isTRUE(options$omega)) list(res_col("omega", "\u03c9", "number_nolead")),
               if (isTRUE(options$alpha_ord)) list(res_col("alpha_ord", T("\u03b1 ordinal", "Ordinal \u03b1"), "number_nolead")),
               if (show_kr20) list(res_col("kr20", "KR-20", "number_nolead")),
               if (isTRUE(options$lambda2)) list(res_col("lambda2", "\u03bb~2~", "number_nolead")),
               if (isTRUE(options$lambda6)) list(res_col("lambda6", "\u03bb~6~", "number_nolead")),
               if (isTRUE(options$split)) list(res_col("split_r", T("*r* entre mitades", "*r* between halves"), "number_nolead"),
                                               res_col("split_sb", "Spearman-Brown", "number_nolead"),
                                               res_col("split_g", "Guttman", "number_nolead")),
               if (isTRUE(options$mean_r)) list(res_col("mean_r", T("*r* media", "Mean *r*"), "number_nolead")))
    sub_k <- vapply(scales, function(sl) if (isTRUE(sl$total)) Inf else length(sl$items), 0)
    scale_cols <- c(scale_cols, rcols)
    ts <- cbind(ts, rt[setdiff(names(rt), c("scale", "k"))])
    scale_notes <- c(scale_notes,
      if (isTRUE(options$alpha) && isTRUE(options$alpha_ci)) T("IC de Feldt.", "Feldt CI."),
      if (isTRUE(options$omega)) if (om == "cfa") T("\u03c9 total de un AFC de un factor (ML, cargas sin estandarizar).", "Total \u03c9 from a one-factor CFA (ML, unstandardized loadings).")
        else T("\u03c9 total de un modelo de un factor (minres), con los \u00edtems tipificados.", "Total \u03c9 from a one-factor model (minres), with standardized items."),
      if (isTRUE(options$omega) && any(sub_k < 3))
        T("\u03c9 necesita al menos tres \u00edtems en la escala.", "\u03c9 needs at least three items in the scale."),
      if (isTRUE(options$omega) && sc$multi) T(paste("No se da \u03c9 del total, porque con subescalas requiere un modelo multidimensional",
                                                     "(v\u00e9ase An\u00e1lisis factorial)."),
                                               paste("\u03c9 is not given for the total, since with subscales it requires a multidimensional model",
                                                     "(see Factor analysis).")),
      if (sc$multi && isTRUE(options$alpha) && !length(sc$shared)) T("\u03b1 estratificado: combina el \u03b1 de cada subescala.", "Stratified \u03b1: combines the \u03b1 of each subscale."),
      if (sc$multi && isTRUE(options$alpha) && length(sc$shared))
        T("El \u03b1 estratificado no se calcula: supone subescalas sin \u00edtems comunes.", "Stratified \u03b1 is not computed: it assumes subscales without common items."),
      if (isTRUE(options$alpha_ord)) T(paste("\u03b1 ordinal: con la matriz de correlaciones polic\u00f3ricas. Se refiere a las variables latentes continuas",
                                            "supuestas tras los \u00edtems, no a la puntuaci\u00f3n observada (la suma de los \u00edtems), cuya fiabilidad",
                                            "suele ser menor (Chalmers, 2018)."),
                                      paste("Ordinal \u03b1: with the polychoric correlation matrix. It refers to the continuous latent variables assumed",
                                            "behind the items, not to the observed score (the sum of the items), whose reliability is usually lower",
                                            "(Chalmers, 2018).")),
      if (ord_fail) T("No se pudieron estimar las correlaciones polic\u00f3ricas en alguna escala.", "Polychoric correlations could not be estimated for some scale."),
      if (isTRUE(options$kr20) && !all01) T("KR-20 solo se calcula con \u00edtems dicot\u00f3micos (0/1).", "KR-20 is only computed with dichotomous (0/1) items."),
      if (show_kr20) T("Con \u00edtems dicot\u00f3micos, KR-20 coincide con \u03b1.", "With dichotomous items, KR-20 equals \u03b1."),
      if (isTRUE(options$split)) T("Dos mitades: \u00edtems impares y pares.", "Split-half: odd and even items."))
    report <- c(report, vapply(seq_len(nrow(rt)), function(i) {
      parts <- c(if (isTRUE(options$alpha)) paste0("\u03b1 = ", fnum(rt$alpha[i], lead = FALSE),
                   if (isTRUE(options$alpha_ci)) paste0(", ", T(paste0("IC ", lvl_txt, " % "), paste0(lvl_txt, "% CI ")),
                                                        format_ci(rt$low[i], rt$high[i], s$decimals, lang, leading_zero = FALSE))),
                 if (isTRUE(options$omega) && !is.na(rt$omega[i])) paste0("\u03c9 = ", fnum(rt$omega[i], lead = FALSE)),
                 if (!is.na(rt$strat[i]) && isTRUE(options$alpha)) paste0(T("\u03b1 estratificado = ", "stratified \u03b1 = "), fnum(rt$strat[i], lead = FALSE)))
      if (!length(parts)) return("")
      paste0(T("Fiabilidad", "Reliability"), if (sc$multi) paste0(" (", scales[[i]]$short, ")"), ": ", paste(parts, collapse = "; "), ".")
    }, ""))
  }
  if (length(scale_cols)) {
    attr(ts, "values") <- ts
    out[[length(out) + 1]] <- result_table(ts, c(list(res_col("scale", T("Escala", "Scale"), "text"),
                                                      res_col("k", T("\u00cdtems", "Items"), "integer"),
                                                      res_col("n", "*N*", "integer")), scale_cols),
                                           title = T("Estad\u00edsticos de la escala", "Scale statistics"), notes = scale_notes)
  }

  # Nota de examen -------------------------------------------------------------------------
  if (isTRUE(options$exam) && type != "multiple") {
    out[[length(out) + 1]] <- note(T(paste("La nota del examen solo se calcula con \u00edtems de opci\u00f3n m\u00faltiple con clave:",
                                           "hacen falta las respuestas para distinguir los errores de las omisiones."),
                                     paste("The exam grade is only computed with multiple-choice items with a key:",
                                           "the responses are needed to tell errors from omissions.")))
  }
  if (!is.null(exam)) {
    k <- attr(exam, "k")
    gm <- options$grade_max
    gm_txt <- format_number(gm, if (gm %% 1 == 0) 0 else 2, lang)
    lab <- c(T("Aciertos", "Correct"), T("Errores", "Errors"), T("Omisiones", "Omissions"),
             T("Puntuaci\u00f3n corregida", "Corrected score"), T(paste0("Nota (sobre ", gm_txt, ")"), paste0("Grade (out of ", gm_txt, ")")))
    ex <- as.data.frame(exam)
    et <- data.frame(stat = lab, mean = colMeans(ex), sd = apply(ex, 2, stats::sd),
                     min = apply(ex, 2, min), max = apply(ex, 2, max), stringsAsFactors = FALSE)
    attr(et, "values") <- et
    pen <- format_number(1 / (k - 1), 2, lang)
    out[[length(out) + 1]] <- result_table(et, list(
      res_col("stat", "", "text"), res_col("mean", "*M*", "number"), res_col("sd", T("*DT*", "*SD*"), "number"),
      res_col("min", T("M\u00edn.", "Min."), "number"), res_col("max", T("M\u00e1x.", "Max."), "number")),
      title = T("Nota del examen", "Exam grade"),
      notes = c(T(sprintf("*N* = %d; %d preguntas con %d opciones de respuesta.", n, length(items), k),
                  sprintf("*N* = %d; %d items with %d response options.", n, length(items), k)),
                T(paste0("Puntuaci\u00f3n corregida = aciertos \u2212 errores / ", k - 1, " (cada error resta ", pen,
                         "; las omisiones no restan). Nota = ", gm_txt, " \u00d7 puntuaci\u00f3n corregida / ", length(items),
                         ". Las notas negativas se mantienen."),
                  paste0("Corrected score = correct \u2212 errors / ", k - 1, " (each error subtracts ", pen,
                         "; omissions do not subtract). Grade = ", gm_txt, " \u00d7 corrected score / ", length(items),
                         ". Negative grades are kept.")),
                T("La dificultad de los \u00edtems usa los aciertos sin corregir.", "Item difficulty uses uncorrected correct answers.")))
    report <- c(report, paste0(T("Nota del examen: *M* = ", "Exam grade: *M* = "), fnum(mean(exam$grade)),
                               T(", *DT* = ", ", *SD* = "), fnum(stats::sd(exam$grade)), "."))
  }
  out[[length(out) + 1]] <- apa_report(report)

  # Gráficos ---------------------------------------------------------------------------
  if (isTRUE(options$plot_total)) {
    df <- do.call(rbind, lapply(scales, function(sl) data.frame(scale = sl$name, total = rowSums(X[, sl$items, drop = FALSE]))))
    df$scale <- factor(df$scale, levels = vapply(scales, `[[`, "", "name"))
    bw <- max(1, diff(range(df$total)) / 20)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$total)) +
      ggplot2::geom_histogram(binwidth = if (dich) 1 else bw, fill = style_fill(), colour = "black", linewidth = .3) +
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
      ggplot2::geom_text(vjust = -0.9, size = text_size(3)) +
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
  full <- function(v) { o <- rep(NA_real_, n_all); o[keep] <- v; o }
  if (isTRUE(options$save_total)) {
    if (sc$multi) for (su in sc$subs) {
      save[[paste0("punt_", save_name(su$name))]] <- list(values = full(rowSums(X[, su$items, drop = FALSE])), measure = "continuous",
        label = T(paste0("Puntuaci\u00f3n en ", su$name), paste0("Score on ", su$name)))
    }
    save[["punt_total"]] <- list(values = full(rowSums(X)), measure = "continuous", label = T("Puntuaci\u00f3n total", "Total score"))
  }
  if (isTRUE(options$save_exam) && !is.null(exam)) {
    labs <- list(correct = T("Aciertos en el examen", "Exam correct answers"), errors = T("Errores en el examen", "Exam errors"),
                 omitted = T("Omisiones en el examen", "Exam omissions"),
                 corrected = T("Puntuaci\u00f3n corregida del examen", "Exam corrected score"), grade = T("Nota del examen", "Exam grade"))
    nm <- c(correct = "examen_aciertos", errors = "examen_errores", omitted = "examen_omisiones",
            corrected = "examen_corregida", grade = "examen_nota")
    for (v in names(nm)) save[[nm[[v]]]] <- list(values = full(exam[[v]]), measure = "continuous", label = labs[[v]])
  }
  do.call(results, c(out, list(save = save)))
}
