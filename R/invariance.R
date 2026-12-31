# Invarianza de medida -------------------------------------------------------------------------
#
# Para el AFC con cualquier estructura (factores correlacionados, bifactor o
# segundo orden), entre grupos o longitudinal (los mismos ítems en varias
# ocasiones). La sintaxis de cada paso la genera semTools::measEq.syntax() a
# partir del modelo configural, con los factores tipificados en el grupo u
# ocasión de referencia (ID.fac = "std.lv") y, con ítems ordinales, la
# identificación de Wu y Estabrook (2016) con la parametrización theta.
#
# Pasos (cada uno añade igualdades al anterior): configural; con ítems
# ordinales, umbrales (Wu y Estabrook, 2016); métrica (cargas); escalar
# (intersecciones); estricta (varianzas residuales, opcional).
#
# Comparación con el paso anterior: Δχ² (lavaan::lavTestLRT; escalado con
# estimadores robustos), ΔCFI, ΔRMSEA y ΔSRMR. Criterios: Chen (2007),
# ΔCFI ≥ −.010, ΔRMSEA ≤ .015 y ΔSRMR ≤ .030 (métrica) o .010 (después);
# Cheung y Rensvold (2002), ΔCFI ≥ −.010.
#
# Invarianza parcial: parámetros liberados (group.partial o long.partial) y
# pruebas de puntuación univariadas (lavaan::lavTestScore) de las igualdades
# del último modelo. Medias y varianzas latentes del modelo escalar. dMACS
# (Nye y Drasgow, 2011), con el modelo configural.

inv_step_defs <- function(ordinal, metric, scalar, strict) {
  base <- if (ordinal) "thresholds" else character(0)
  st <- list(list(id = "configural", equal = character(0)))
  if (ordinal) st[[length(st) + 1]] <- list(id = "thresholds", equal = "thresholds")
  if (metric || scalar || strict) st[[length(st) + 1]] <- list(id = "metric", equal = c(base, "loadings"))
  if (scalar || strict) st[[length(st) + 1]] <- list(id = "scalar", equal = c(base, "loadings", "intercepts"))
  if (strict) st[[length(st) + 1]] <- list(id = "strict", equal = c(base, "loadings", "intercepts", "residuals"))
  st
}

inv_step_label <- function(id, lang) {
  es <- c(configural = "Configural", thresholds = "Umbrales", metric = "M\u00e9trica (cargas)",
          scalar = "Escalar (intersecciones)", strict = "Estricta (residuos)")
  en <- c(configural = "Configural", thresholds = "Thresholds", metric = "Metric (loadings)",
          scalar = "Scalar (intercepts)", strict = "Strict (residuals)")
  unname(if (lang == "es") es[id] else en[id])
}

# Ajuste de un paso. setup: list(type = "groups"/"long", data, group,
# ordered, estimator, missing, long_fac, long_ind, auto).
inv_fit_step <- function(syntax, equal, partial, setup) {
  args <- list(configural.model = paste(syntax, collapse = "\n"), data = setup$data, ID.fac = "std.lv", return.fit = TRUE,
               estimator = setup$estimator, warn = FALSE)
  if (length(setup$ordered)) {
    args$ordered <- setup$ordered
    args$ID.cat <- "Wu.Estabrook.2016"
    args$parameterization <- "theta"
  }
  if (identical(setup$missing, "fiml")) args$missing <- "ml"
  if (setup$type == "groups") {
    args$group <- setup$group
    # Grupos en el orden de las categorías (sin group.label, lavaan los
    # numera por orden de aparición en los datos).
    if (is.factor(setup$data[[setup$group]])) args$group.label <- levels(setup$data[[setup$group]])
    if (length(equal)) args$group.equal <- equal
    if (length(partial)) args$group.partial <- partial
  } else {
    args$longFacNames <- setup$long_fac
    args$longIndNames <- setup$long_ind
    if (length(equal)) args$long.equal <- equal
    if (length(partial)) args$long.partial <- partial
    args$auto <- setup$auto
  }
  warns <- character(0)
  check_lavaan_syntax(args$configural.model)
  fit <- withCallingHandlers(do.call(semTools::measEq.syntax, args), warning = function(w) {
    warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning")
  })
  list(fit = fit, warnings = warns)
}

inv_fm <- function(fit, robust) {
  fm <- tryCatch(suppressWarnings(lavaan::fitMeasures(fit)), error = function(e) c(npar = NA_real_))
  g <- function(nm) if (nm %in% names(fm)) unname(fm[[nm]]) else NA_real_
  pick <- function(base) {
    v <- if (robust) g(paste0(base, ".robust")) else NA
    if (is.na(v) && robust) v <- g(paste0(base, ".scaled"))
    if (is.na(v)) v <- g(base)
    v
  }
  list(chisq = if (robust && !is.na(g("chisq.scaled"))) g("chisq.scaled") else g("chisq"),
       df = if (robust && !is.na(g("df.scaled"))) g("df.scaled") else g("df"),
       cfi = pick("cfi"), tli = pick("tli"), rmsea = pick("rmsea"), srmr = g("srmr"))
}

inv_lrt <- function(prev, cur) {
  a <- tryCatch(suppressWarnings(lavaan::lavTestLRT(prev, cur)), error = function(e) NULL)
  if (is.null(a) || nrow(a) < 2) return(c(dchisq = NA, ddf = NA, p = NA))
  cn <- names(a)
  c(dchisq = a[2, grep("Chisq diff", cn)[1]], ddf = a[2, grep("Df diff", cn)[1]], p = a[2, grep("Pr\\(>", cn)[1]])
}

inv_holds <- function(step, d, criteria) {
  if (any(is.na(d[c("cfi")]))) return(NA)
  ok <- d[["cfi"]] >= -.010
  if (criteria == "chen") {
    srmr_cut <- if (step %in% c("metric", "thresholds")) .030 else .010
    ok <- ok && (is.na(d[["rmsea"]]) || d[["rmsea"]] <= .015) && (is.na(d[["srmr"]]) || d[["srmr"]] <= srmr_cut)
  }
  ok
}

# Parámetros liberados (invarianza parcial) en la sintaxis de measEq. Cada
# texto elegido empieza por λ (carga), ν/τ (intersección o umbrales) o θ
# (varianza residual), seguido del ítem. fac_of: factores (alias) en los que
# carga cada ítem; nthr: número de umbrales de cada ítem ordinal.
inv_prefixes <- function() c(load = "\u03bb ", int = "\u03bd/\u03c4 ", res = "\u03b8 ")

inv_free_choices <- function(items) {
  if (!length(items)) return(character(0))
  pf <- inv_prefixes()
  c(paste0(pf[["load"]], items), paste0(pf[["int"]], items), paste0(pf[["res"]], items))
}

inv_partial <- function(free, items, alias, fac_of, nthr) {
  pf <- inv_prefixes()
  out <- character(0)
  for (f in free) {
    kind <- names(pf)[vapply(pf, function(x) startsWith(f, x), TRUE)][1]
    if (is.na(kind)) next
    i <- match(substring(f, nchar(pf[[kind]]) + 1), items)
    if (is.na(i)) next
    a <- alias[i]
    out <- c(out, switch(kind,
      load = paste0(fac_of[[i]], "=~", a),
      int = if (!is.na(nthr[i]) && nthr[i] > 0) paste0(a, "|t", seq_len(nthr[i])) else paste0(a, "~1"),
      res = paste0(a, "~~", a)))
  }
  unique(out)
}

# Pruebas de puntuación univariadas de las igualdades de un modelo.
inv_score_tests <- function(fit, describe) {
  st <- tryCatch(lavaan::lavTestScore(fit, cumulative = FALSE)$uni, error = function(e) NULL)
  if (is.null(st) || !nrow(st)) return(NULL)
  pt <- lavaan::parTable(fit)
  desc <- vapply(seq_len(nrow(st)), function(i) {
    r <- pt[pt$plabel == st$rhs[i], ]
    if (!nrow(r)) r <- pt[pt$plabel == st$lhs[i], ]
    if (!nrow(r)) return(NA_character_)
    describe(r[1, ])
  }, "")
  out <- data.frame(param = desc, x2 = st$X2, df = st$df, p = st$p.value, stringsAsFactors = FALSE)
  out <- out[!is.na(out$param), ]
  out[order(-out$x2), ]
}

# dMACS de cada ítem (grupo focal frente al de referencia) con las
# estimaciones del modelo configural sin estandarizar (Nye y Drasgow, 2011).
inv_dmacs <- function(fit, data, group, alias) {
  est <- lavaan::lavInspect(fit, "est")
  labs <- lavaan::lavInspect(fit, "group.label")
  if (length(labs) < 2) return(NULL)
  ref <- est[[1]]
  sd_of <- function(g, a) stats::sd(data[[a]][data[[group]] == labs[g]], na.rm = TRUE)
  n_of <- function(g) sum(data[[group]] == labs[g], na.rm = TRUE)
  rows <- list()
  for (g in 2:length(labs)) {
    foc <- est[[g]]
    for (a in alias) {
      if (!a %in% rownames(ref$lambda)) next
      dl <- foc$lambda[a, ] - ref$lambda[a, ]
      dn <- if (!is.null(foc$nu)) foc$nu[a, 1] - ref$nu[a, 1] else 0
      mu <- if (!is.null(foc$alpha)) foc$alpha[, 1] else rep(0, length(dl))
      psi <- foc$psi
      e2 <- (dn + sum(dl * mu))^2 + as.numeric(t(dl) %*% psi %*% dl)
      n1 <- n_of(1); n2 <- n_of(g)
      sp <- sqrt(((n1 - 1) * sd_of(1, a)^2 + (n2 - 1) * sd_of(g, a)^2) / (n1 + n2 - 2))
      rows[[length(rows) + 1]] <- data.frame(group = labs[g], alias = a, dmacs = sqrt(e2) / sp, stringsAsFactors = FALSE)
    }
  }
  do.call(rbind, rows)
}

# Sintaxis de cada ocasión (invarianza longitudinal): los factores (F, G, H)
# llevan el sufijo _o<t>; los ítems, los de la ocasión t; las etiquetas de
# igualdad, también el sufijo (para que no se igualen entre ocasiones).
inv_occasion_lines <- function(lines, t, map) {
  out <- gsub("\\b([FGH][0-9]+)\\b", paste0("\\1_o", t), lines, perl = TRUE)
  out <- gsub("\\b(eq[0-9]+)\\*", paste0("\\1_o", t, "*"), out, perl = TRUE)
  for (a in names(map)) out <- gsub(paste0("\\b", a, "\\b"), map[[a]], out, perl = TRUE)
  out
}

# Salida de la invarianza de medida. Devuelve list(items, report).
fa_invariance_output <- function(syntax, Xf, data, keep, items, alias, inames, lat_names, fac_of, ordered, estimator, miss,
                                 options, s, lang, robust, structure, use_syntax, model_items) {
  T <- function(es, en) if (lang == "es") es else en
  fnum <- function(x, d = s$decimals, lead = TRUE) format_number(x, d, lang, leading_zero = lead)
  type <- options$inv_type
  out <- list(); notes <- character(0)
  done <- function(...) list(items = list(...), report = character(0))
  if (type == "groups") {
    gv <- options$inv_group
    if (!length(gv) || !nzchar(gv[1])) return(done(note(T("Para la invarianza entre grupos, elige la variable de grupos (en Variables).",
                                                           "For invariance across groups, choose the grouping variable (in Variables)."))))
    g <- data[[gv]][keep]
    g <- if (is.factor(g)) as.character(droplevels(g)) else as.character(g)
    d <- Xf; d$.grp <- g
    d <- d[!is.na(d$.grp), , drop = FALSE]
    if (any(is.na(g))) notes <- c(notes, T(sprintf("Se excluyen %d casos sin grupo.", sum(is.na(g))), sprintf("%d cases without a group are excluded.", sum(is.na(g)))))
    lv <- if (is.factor(data[[gv]])) intersect(levels(data[[gv]]), unique(d$.grp)) else sort(unique(d$.grp))
    d$.grp <- factor(d$.grp, levels = lv)
    tab <- table(d$.grp)
    if (length(tab) < 2) return(done(error_message(T("La variable de grupos necesita al menos dos grupos.", "The grouping variable needs at least two groups."))))
    if (any(tab <= length(model_items)))
      notes <- c(notes, T(paste0("Hay grupos con no m\u00e1s casos que \u00edtems: ", paste(names(tab)[tab <= length(model_items)], collapse = ", "),
                                 ". Las estimaciones pueden ser inestables."),
                          paste0("Some groups have no more cases than items: ", paste(names(tab)[tab <= length(model_items)], collapse = ", "),
                                 ". The estimates may be unstable.")))
    setup <- list(type = "groups", data = d, group = ".grp", ordered = ordered, estimator = estimator, missing = miss)
    base <- syntax
    unit <- T("Grupo", "Group")
    ref_label <- lv[1]
    part_items <- model_items
  } else {
    occ <- options$occasions
    if (use_syntax) return(done(note(T("La invarianza longitudinal se define con el control de factores y sus \u00edtems, no con la sintaxis de lavaan.",
                                       "Longitudinal invariance is defined with the factors and their items, not with the lavaan syntax."))))
    if (length(occ) < 2) return(done(note(T("Para la invarianza longitudinal, define al menos dos ocasiones con sus \u00edtems.",
                                            "For longitudinal invariance, define at least two occasions with their items."))))
    ni <- lengths(lapply(occ, `[[`, "items"))
    if (any(ni != ni[1])) return(done(error_message(T("Todas las ocasiones deben tener el mismo n\u00famero de \u00edtems, en el mismo orden.",
                                                      "All occasions must have the same number of items, in the same order."))))
    first <- occ[[1]]$items
    if (!all(model_items %in% first))
      return(done(error_message(T("Los factores del modelo deben definirse con los \u00edtems de la primera ocasi\u00f3n.",
                                  "The model factors must be defined with the items of the first occasion."))))
    if (anyDuplicated(unlist(lapply(occ, `[[`, "items"))))
      return(done(error_message(T("Cada \u00edtem debe estar en una sola ocasi\u00f3n.", "Each item must be in a single occasion."))))
    a1 <- alias[match(first, items)]
    nocc <- length(occ)
    maps <- lapply(seq_len(nocc), function(t) stats::setNames(alias[match(occ[[t]]$items, items)], a1))
    lines <- unlist(lapply(seq_len(nocc), function(t) inv_occasion_lines(syntax, t, maps[[t]])))
    lat <- unique(unlist(regmatches(syntax, gregexpr("\\b[FGH][0-9]+\\b", syntax, perl = TRUE))))
    if (structure == "bifactor") {
      # Bifactor: cada factor solo se correlaciona consigo mismo en otras ocasiones.
      allv <- unlist(lapply(seq_len(nocc), function(t) paste0(lat, "_o", t)))
      pr <- utils::combn(allv, 2)
      base_of <- function(x) sub("_o[0-9]+$", "", x)
      occ_of <- function(x) sub("^.*_o", "", x)
      cross <- base_of(pr[1, ]) != base_of(pr[2, ]) & occ_of(pr[1, ]) != occ_of(pr[2, ])
      if (any(cross)) lines <- c(lines, paste(pr[1, cross], "~~ 0*", pr[2, cross]))
    }
    used <- intersect(a1, unlist(regmatches(syntax, gregexpr("\\bv[0-9]+\\b", syntax, perl = TRUE))))
    setup <- list(type = "long", data = Xf, ordered = intersect(ordered, unlist(maps)), estimator = estimator, missing = miss,
                  long_fac = stats::setNames(lapply(lat, function(f) paste0(f, "_o", seq_len(nocc))), lat),
                  long_ind = stats::setNames(lapply(used, function(a) vapply(maps, function(m) m[[a]], "")), used),
                  auto = if (isTRUE(options$inv_long_cor)) "all" else 0L)
    base <- lines
    unit <- T("Ocasi\u00f3n", "Occasion")
    occ_names <- vapply(seq_len(nocc), function(t) if (nzchar(occ[[t]]$name)) occ[[t]]$name else paste0(T("Ocasi\u00f3n ", "Occasion "), t), "")
    ref_label <- occ_names[1]
    part_items <- first
  }
  ordinal <- length(setup$ordered) > 0
  steps <- inv_step_defs(ordinal, isTRUE(options$inv_metric), isTRUE(options$inv_scalar), isTRUE(options$inv_strict))
  nthr <- vapply(alias, function(a) if (a %in% setup$ordered) length(unique(stats::na.omit(Xf[[a]]))) - 1L else NA_integer_, 0L)
  partial <- inv_partial(options$inv_free, items, alias, fac_of, nthr)
  fits <- list(); warns <- character(0)
  prog <- make_progress(T("invarianza, paso", "invariance, step"), T("de", "of"))
  for (i in seq_along(steps)) {
    if (!is.null(prog)) prog(i, length(steps))
    r <- tryCatch(cached("measeq", list(base, setup, steps[[i]]$equal, if (i > 1) partial),
                         inv_fit_step(base, steps[[i]]$equal, if (i > 1) partial else character(0), setup)),
                  error = function(e) e)
    if (inherits(r, "error")) {
      notes <- c(notes, T(paste0("No se pudo estimar el modelo ", tolower(inv_step_label(steps[[i]]$id, lang)), ": ", conditionMessage(r)),
                          paste0("The ", tolower(inv_step_label(steps[[i]]$id, lang)), " model could not be fitted: ", conditionMessage(r))))
      break
    }
    fits[[i]] <- r$fit; warns <- c(warns, r$warnings)
  }
  if (!length(fits)) return(list(items = list(error_message(paste(notes, collapse = " "))), report = character(0)))
  steps <- steps[seq_along(fits)]
  fms <- lapply(fits, inv_fm, robust = robust)
  holds <- rep(NA, length(fits))
  rows <- lapply(seq_along(fits), function(i) {
    f <- fms[[i]]
    row <- data.frame(step = inv_step_label(steps[[i]]$id, lang), chisq = f$chisq, df = f$df, cfi = f$cfi, rmsea = f$rmsea, srmr = f$srmr,
                      dchisq = NA_real_, ddf = NA_real_, p = NA_real_, dcfi = NA_real_, drmsea = NA_real_, dsrmr = NA_real_, holds = "\u2014",
                      stringsAsFactors = FALSE)
    if (i > 1) {
      lr <- inv_lrt(fits[[i - 1]], fits[[i]])
      d <- c(cfi = f$cfi - fms[[i - 1]]$cfi, rmsea = f$rmsea - fms[[i - 1]]$rmsea, srmr = f$srmr - fms[[i - 1]]$srmr)
      h <- inv_holds(steps[[i]]$id, d, options$inv_criteria)
      holds[i] <<- h
      row$dchisq <- lr[["dchisq"]]; row$ddf <- lr[["ddf"]]; row$p <- lr[["p"]]
      row$dcfi <- d[["cfi"]]; row$drmsea <- d[["rmsea"]]; row$dsrmr <- d[["srmr"]]
      row$holds <- if (is.na(h)) "\u2014" else if (h) T("S\u00ed", "Yes") else "No"
    }
    row
  })
  tab <- do.call(rbind, rows)
  attr(tab, "values") <- tab
  last_ok <- 1
  for (i in seq_along(fits)[-1]) if (isTRUE(holds[i])) last_ok <- i else break
  crit_txt <- if (identical(options$inv_criteria, "cheung"))
    dec_text(T("Se mantiene si \u0394CFI \u2265 \u2212.010 (Cheung y Rensvold, 2002).", "It holds if \u0394CFI \u2265 \u2212.010 (Cheung and Rensvold, 2002)."))
  else dec_text(T("Se mantiene si \u0394CFI \u2265 \u2212.010, \u0394RMSEA \u2264 .015 y \u0394SRMR \u2264 .030 en la m\u00e9trica (.010 en las siguientes) (Chen, 2007).",
         "It holds if \u0394CFI \u2265 \u2212.010, \u0394RMSEA \u2264 .015 and \u0394SRMR \u2264 .030 for metric (.010 for the following) (Chen, 2007)."))
  out[[length(out) + 1]] <- result_table(tab, list(
    res_col("step", T("Modelo", "Model"), "text"), res_col("chisq", "\u03c7\u00b2", "number"), res_col("df", T("*gl*", "*df*"), "integer"),
    res_col("cfi", "CFI", "number_nolead"), res_col("rmsea", "RMSEA", "number_nolead"), res_col("srmr", "SRMR", "number_nolead"),
    res_col("dchisq", "\u0394\u03c7\u00b2", "number"), res_col("ddf", T("\u0394*gl*", "\u0394*df*"), "integer"), res_col("p", "*p*", "p"),
    res_col("dcfi", "\u0394CFI", "number_nolead"), res_col("drmsea", "\u0394RMSEA", "number_nolead"), res_col("dsrmr", "\u0394SRMR", "number_nolead"),
    res_col("holds", T("Se mantiene", "Holds"), "text")),
    title = if (type == "groups") T("Invarianza de medida entre grupos", "Measurement invariance across groups")
            else T("Invarianza de medida longitudinal", "Longitudinal measurement invariance"),
    notes = c(T(paste0("Cada modelo a\u00f1ade igualdades al anterior. \u0394: diferencia con el modelo anterior",
                       if (robust) " (\u0394\u03c7\u00b2 escalado; Satorra y Bentler, 2001)" else "", "."),
                paste0("Each model adds equalities to the previous one. \u0394: difference from the previous model",
                       if (robust) " (scaled \u0394\u03c7\u00b2; Satorra and Bentler, 2001)" else "", ".")),
              crit_txt,
              if (type == "groups") T(sprintf("Grupos (*n*): %s. Factores tipificados en el grupo de referencia (%s).",
                                              paste0(names(table(setup$data$.grp)), " (", as.integer(table(setup$data$.grp)), ")", collapse = ", "), ref_label),
                                      sprintf("Groups (*n*): %s. Factors standardized in the reference group (%s).",
                                              paste0(names(table(setup$data$.grp)), " (", as.integer(table(setup$data$.grp)), ")", collapse = ", "), ref_label))
              else c(T(sprintf("Ocasiones: %s. Factores tipificados en la primera ocasi\u00f3n.", paste(occ_names, collapse = ", ")),
                       sprintf("Occasions: %s. Factors standardized on the first occasion.", paste(occ_names, collapse = ", "))),
                     if (isTRUE(options$inv_long_cor)) T("Los errores del mismo \u00edtem se correlacionan entre ocasiones.",
                                                         "The errors of the same item are correlated across occasions.")),
              if (ordinal) T(paste("\u00cdtems ordinales: identificaci\u00f3n de Wu y Estabrook (2016) con la parametrizaci\u00f3n theta; los umbrales",
                                   "se igualan antes que las cargas, y en la escalar se igualan las intersecciones de las variables latentes de respuesta."),
                             paste("Ordinal items: Wu and Estabrook (2016) identification with the theta parameterization; thresholds are",
                                   "constrained before loadings, and the scalar model constrains the intercepts of the latent response variables.")),
              if (length(options$inv_free)) T(paste0("Par\u00e1metros liberados (invarianza parcial): ", paste(options$inv_free, collapse = "; "), "."),
                                              paste0("Freed parameters (partial invariance): ", paste(options$inv_free, collapse = "; "), ".")),
              notes))
  report <- T(sprintf("Se mantuvo la invarianza %s (%s).", tolower(inv_step_label(steps[[last_ok]]$id, lang)),
                      if (type == "groups") "entre grupos" else "longitudinal"),
              sprintf("%s invariance held (%s).", inv_step_label(steps[[last_ok]]$id, lang),
                      if (type == "groups") "across groups" else "longitudinal"))

  glabels <- if (type == "groups") levels(setup$data$.grp) else occ_names
  # Nombre de un parámetro de lavaan (alias a nombres).
  nm <- function(x) {
    b <- sub("_o[0-9]+$", "", x)
    o <- if (grepl("_o[0-9]+$", x)) as.integer(sub("^.*_o", "", x)) else NA
    lab <- if (b %in% names(inames)) unname(inames[b]) else if (b %in% names(lat_names)) unname(lat_names[b]) else x
    if (!is.na(o)) paste0(lab, " (", glabels[o], ")") else lab
  }
  describe <- function(r) {
    par <- switch(r$op, "=~" = paste0("\u03bb ", nm(r$rhs), " (", nm(r$lhs), ")"), "~1" = paste0("\u03bd ", nm(r$lhs)),
                  "|" = paste0("\u03c4 ", nm(r$lhs), " (", r$rhs, ")"), "~~" = paste0("\u03b8 ", nm(r$lhs)),
                  paste(nm(r$lhs), r$op, nm(r$rhs)))
    if (type == "groups") paste0(par, " \u2014 ", glabels[r$group]) else par
  }
  # Pruebas de puntuación: en el primer modelo que no se mantiene o en el último.
  if (isTRUE(options$inv_score) && length(fits) > 1) {
    j <- if (last_ok < length(fits)) last_ok + 1 else length(fits)
    sc <- inv_score_tests(fits[[j]], describe)
    if (!is.null(sc) && nrow(sc)) {
      sc <- utils::head(sc, 10); attr(sc, "values") <- sc
      out[[length(out) + 1]] <- result_table(sc, list(res_col("param", T("Par\u00e1metro", "Parameter"), "text"), res_col("x2", "\u03c7\u00b2", "number"),
                                                      res_col("df", T("*gl*", "*df*"), "integer"), res_col("p", "*p*", "p")),
        title = T("Igualdades que m\u00e1s empeoran el ajuste", "Equalities that most worsen fit"),
        notes = c(T(sprintf(paste("Prueba de puntuaci\u00f3n (multiplicador de Lagrange) de cada igualdad del modelo %s: cu\u00e1nto bajar\u00eda el \u03c7\u00b2",
                                  "al liberar el par\u00e1metro en ese %s. Las 10 mayores. \u03bb: carga; \u03bd: intersecci\u00f3n; \u03c4: umbral; \u03b8: varianza residual."),
                            tolower(inv_step_label(steps[[j]]$id, lang)), tolower(unit)),
                    sprintf(paste("Score (Lagrange multiplier) test of each equality of the %s model: how much \u03c7\u00b2 would drop by freeing",
                                  "the parameter in that %s. The 10 largest. \u03bb: loading; \u03bd: intercept; \u03c4: threshold; \u03b8: residual variance."),
                            tolower(inv_step_label(steps[[j]]$id, lang)), tolower(unit)))))
    }
  }
  # Medias y varianzas latentes (modelo escalar).
  si <- which(vapply(steps, `[[`, "", "id") %in% c("scalar", "strict"))[1]
  if (isTRUE(options$inv_means) && !is.na(si)) {
    pe <- lavaan::parameterEstimates(fits[[si]])
    latb <- function(x) sub("_o[0-9]+$", "", x)
    is_lat <- latb(pe$lhs) %in% names(lat_names)
    pick <- if (type == "groups") pe$group >= 2 else grepl("_o([2-9]|[1-9][0-9]+)$", pe$lhs)
    mrow <- pe[is_lat & pick & pe$op == "~1", ]
    vrow <- pe[is_lat & pick & pe$op == "~~" & pe$lhs == pe$rhs, ]
    if (nrow(mrow)) {
      key <- function(r) paste(r$lhs, if (type == "groups") r$group else "")
      vv <- vrow$est[match(key(mrow), key(vrow))]
      mt <- data.frame(factor = vapply(latb(mrow$lhs), function(x) unname(lat_names[x]), ""),
                       unit = if (type == "groups") glabels[mrow$group] else glabels[as.integer(sub("^.*_o", "", mrow$lhs))],
                       mean = mrow$est, se = mrow$se, p = mrow$pvalue, var = vv, stringsAsFactors = FALSE)
      attr(mt, "values") <- mt
      out[[length(out) + 1]] <- result_table(mt, list(res_col("factor", T("Factor", "Factor"), "text"), res_col("unit", unit, "text"),
                                                      res_col("mean", T("Media", "Mean"), "number"), res_col("se", T("*ET*", "*SE*"), "number"),
                                                      res_col("p", "*p*", "p"), res_col("var", T("Varianza", "Variance"), "number")),
        title = T("Medias y varianzas latentes", "Latent means and variances"),
        notes = c(T(sprintf(paste("Modelo %s. %s de referencia: %s (media 0 y varianza 1); las medias de los dem\u00e1s est\u00e1n en unidades de",
                                  "desviaci\u00f3n t\u00edpica del factor en el de referencia."), tolower(inv_step_label(steps[[si]]$id, lang)), unit, ref_label),
                    sprintf(paste("%s model. Reference %s: %s (mean 0 and variance 1); the other means are in standard deviation units",
                                  "of the factor in the reference one."), inv_step_label(steps[[si]]$id, lang), tolower(unit), ref_label)),
                  if (last_ok < si) T("La invarianza escalar no se mantiene seg\u00fan los criterios: compara las medias con cautela o con invarianza parcial.",
                                      "Scalar invariance does not hold according to the criteria: compare the means with caution or with partial invariance.")))
    }
  } else if (isTRUE(options$inv_means) && is.na(si)) {
    out[[length(out) + 1]] <- note(T("Las medias latentes se comparan con la invarianza escalar (m\u00e1rcala en los pasos).",
                                     "Latent means are compared with scalar invariance (tick it in the steps)."))
  }
  # dMACS (grupos, ítems cuantitativos).
  if (isTRUE(options$inv_dmacs) && type == "groups") {
    if (ordinal) {
      out[[length(out) + 1]] <- note(T("dMACS solo se calcula con \u00edtems cuantitativos.", "dMACS is only computed with quantitative items."))
    } else {
      dm <- tryCatch(inv_dmacs(fits[[1]], setup$data, ".grp", alias[match(part_items, items)]), error = function(e) NULL)
      if (!is.null(dm) && nrow(dm)) {
        dm <- data.frame(item = unname(inames[dm$alias]), group = dm$group, dmacs = dm$dmacs, stringsAsFactors = FALSE)
        attr(dm, "values") <- dm
        out[[length(out) + 1]] <- result_table(dm, list(res_col("item", T("\u00cdtem", "Item"), "text"), res_col("group", T("Grupo", "Group"), "text"),
                                                        res_col("dmacs", "dMACS", "number")),
          title = T("Tama\u00f1o del efecto de la no invarianza (dMACS)", "Effect size of non-invariance (dMACS)"),
          notes = T(sprintf(paste("dMACS (Nye y Drasgow, 2011): diferencia media esperada en el \u00edtem entre el grupo y el de referencia (%s) para",
                                  "un mismo nivel del factor, en unidades de la desviaci\u00f3n t\u00edpica combinada del \u00edtem. Con el modelo configural."), ref_label),
                    sprintf(paste("dMACS (Nye and Drasgow, 2011): expected mean difference on the item between the group and the reference one (%s)",
                                  "at the same level of the factor, in units of the item's pooled standard deviation. From the configural model."), ref_label)))
      }
    }
  }
  # Cargas estandarizadas por grupo u ocasión (último modelo que se mantiene).
  if (isTRUE(options$inv_by_group)) {
    std <- lavaan::lavInspect(fits[[last_ok]], "std")
    if (type == "groups") {
      rows <- lapply(seq_along(std), function(g) {
        L <- unclass(std[[g]]$lambda)
        w <- which(abs(L) > 1e-8, arr.ind = TRUE)
        data.frame(unit = glabels[g], factor = vapply(colnames(L)[w[, 2]], function(x) unname(lat_names[x]), ""),
                   item = unname(inames[rownames(L)[w[, 1]]]), l = L[w], stringsAsFactors = FALSE)
      })
    } else {
      L <- unclass((if (is.list(std$lambda)) std else std[[1]])$lambda)
      w <- which(abs(L) > 1e-8, arr.ind = TRUE)
      rows <- list(data.frame(unit = glabels[as.integer(sub("^.*_o", "", colnames(L)[w[, 2]]))],
                              factor = vapply(sub("_o[0-9]+$", "", colnames(L)[w[, 2]]), function(x) unname(lat_names[x]), ""),
                              item = unname(inames[rownames(L)[w[, 1]]]), l = L[w], stringsAsFactors = FALSE))
    }
    bt <- do.call(rbind, rows)
    bt <- bt[order(match(bt$unit, glabels), match(bt$factor, lat_names)), ]
    attr(bt, "values") <- bt
    out[[length(out) + 1]] <- result_table(bt, list(res_col("unit", unit, "text"), res_col("factor", T("Factor", "Factor"), "text"),
                                                    res_col("item", T("\u00cdtem", "Item"), "text"), res_col("l", "\u03bb", "number_nolead")),
      title = T("Cargas estandarizadas en cada grupo u ocasi\u00f3n", "Standardized loadings in each group or occasion"),
      notes = T(sprintf("Modelo %s (el \u00faltimo que se mantiene).", tolower(inv_step_label(steps[[last_ok]]$id, lang))),
                sprintf("%s model (the last one that holds).", inv_step_label(steps[[last_ok]]$id, lang))))
  }
  if (length(warns)) out[[length(out) + 1]] <- note(paste(T("Avisos de lavaan (invarianza):", "lavaan warnings (invariance):"), paste(unique(warns), collapse = " ")))
  list(items = out, report = report)
}
