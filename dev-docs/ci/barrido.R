# Barrido de todo el programa (revisión antes de una versión): cada análisis y
# gráfico con sus opciones por defecto, con todas las casillas activadas y con
# cada valor de cada elección; en español e inglés, con punto y coma decimal y
# con los formatos APA, AMA y Chicago. Cada resultado se dibuja y se exporta a
# Word y a HTML. Anota los errores de R (fallos del programa) y los avisos en
# rojo de los resultados (a revisar: muchos son esperables con unas variables
# elegidas al azar).
#
# Uso: Rscript dev-docs/ci/barrido.R [salida.tsv] [análisis separados por comas]
args <- commandArgs(TRUE)
out_file <- if (length(args)) args[1] else "barrido.tsv"
only <- if (length(args) > 1) strsplit(args[2], ",")[[1]] else NULL
suppressMessages(pkgload::load_all(".", quiet = TRUE))
options(comet.debug = TRUE)

ds <- example_dataset()
d <- analysis_data(ds)
meas <- vapply(ds$vars, `[[`, "", "measure")
items_like <- c(paste0("apo", 1:4), paste0("pro", 1:4), paste0("evi", 1:4))
pick_vars <- function(o, used) {
  cand <- names(meas)[meas %in% o$measures & names(meas) != "id"]
  pref <- switch(o$id,
    items = , scale_items = , raters = items_like,
    vars = , dv = , dvs = , y = , x = c("ansiedad_post", "ansiedad_pre", "edad", "apo1", "ans1"),
    group = , factor = , between = , groups = , inv_group = c("grupo", "sexo"),
    NULL)
  cand <- c(intersect(pref, cand), setdiff(cand, pref))
  cand <- setdiff(cand, used)
  if (!length(cand)) return(character(0))
  if (isTRUE(o$multiple)) utils::head(cand, if (o$id %in% c("items", "scale_items")) 12 else 3) else cand[1]
}

# Opciones de partida: las variables y lo mínimo para que el análisis tenga
# sentido en los casos conocidos.
base_options <- function(a) {
  fl <- flatten_options(a$options)
  o <- list(); used <- character(0)
  for (x in fl) if (identical(x$type, "variables")) {
    v <- pick_vars(x, used)
    if (length(v)) { o[[x$id]] <- v; used <- c(used, v) }
  }
  fs <- list(list(name = "Apoyo", items = paste0("apo", 1:4)), list(name = "Resol", items = paste0("pro", 1:4)),
             list(name = "Evit", items = paste0("evi", 1:4)))
  switch(a$id,
    factor = { o$items <- items_like; o$n_factors <- 3; o$factors <- fs },
    sem = { o <- list(items = c(paste0("apo", 1:4), paste0("pro", 1:4)), factors = fs[1:2], observed = c("ansiedad_post", "edad"),
                      exogenous = c("Apoyo", "edad"), mediators = "Resol", endogenous = "ansiedad_post",
                      paths = list(list(from = "Apoyo", to = "Resol"), list(from = "Resol", to = "ansiedad_post"),
                                   list(from = "edad", to = "ansiedad_post"))) },
    items = , norms = { o$items <- paste0("ans", 1:6) },
    agreement = { o$raters <- paste0("ans", 1:3) },
    dimensionality = { o$items <- items_like },
    NULL)
  o
}

settings_list <- list(
  es_apa = utils::modifyList(default_settings(), list(results_lang = "es", decimal = ".", pub_style = "apa")),
  en_ama = utils::modifyList(default_settings(), list(results_lang = "en", decimal = ",", pub_style = "ama")),
  es_chi = utils::modifyList(default_settings(), list(results_lang = "es", decimal = ",", pub_style = "chicago"))
)
# Opciones lentas que se dejan como están (réplicas y remuestreos largos).
slow <- c("ecfa_split", "boot_ega", "cd", "nest", "bootstrap", "mc_ci")

rows <- list()
note <- function(...) rows[[length(rows) + 1]] <<- data.frame(..., stringsAsFactors = FALSE)
all <- Filter(function(a) a$status == "available", list_analyses())
if (!is.null(only)) all <- Filter(function(a) a$id %in% only, all)
for (a in all) {
  t0 <- Sys.time()
  fl <- flatten_options(a$options)
  def <- default_options(a)
  b <- base_options(a)
  vs <- list(defaults = b)
  chk <- Filter(function(o) o$type == "checkbox" && !o$id %in% slow, fl)
  vs$all_on <- utils::modifyList(b, stats::setNames(lapply(chk, function(o) TRUE), vapply(chk, `[[`, "", "id")))
  for (o in fl) if (o$type == "choice" && length(o$choices) > 1)
    for (ch in setdiff(names(o$choices), def[[o$id]])) vs[[paste0(o$id, "=", ch)]] <- utils::modifyList(b, stats::setNames(list(ch), o$id))
  for (v in names(vs)) {
    sets <- if (v %in% c("defaults", "all_on")) names(settings_list) else "es_apa"
    for (sn in sets) {
      st <- settings_list[[sn]]
      r <- tryCatch(suppressWarnings(run_analysis(a$id, ds, vs[[v]], lang = st$results_lang, settings = st)), error = function(e) e)
      if (inherits(r, "error")) { note(analysis = a$id, variant = v, settings = sn, kind = "R", message = conditionMessage(r)); next }
      for (it in r$items) if (identical(it$type, "error"))
        note(analysis = a$id, variant = v, settings = sn, kind = "aviso", message = substr(localize(it$text, st$results_lang), 1, 200))
      h <- tryCatch(as.character(render_results(r, st)), error = function(e) e)
      if (inherits(h, "error")) note(analysis = a$id, variant = v, settings = sn, kind = "render", message = conditionMessage(h))
      if (v %in% c("defaults", "all_on")) {
        f <- tempfile(fileext = ".docx")
        e1 <- tryCatch({ export_results_docx(list(list(title = a$id, result = r)), f, st); NULL }, error = function(e) conditionMessage(e))
        if (!is.null(e1)) note(analysis = a$id, variant = v, settings = sn, kind = "docx", message = e1)
        e2 <- tryCatch({ export_results_html(list(list(title = a$id, result = r)), st); NULL }, error = function(e) conditionMessage(e))
        if (!is.null(e2)) note(analysis = a$id, variant = v, settings = sn, kind = "html", message = e2)
      }
    }
  }
  message(sprintf("%-22s %4d variantes  %5.0f s", a$id, length(vs), as.numeric(Sys.time() - t0, units = "secs")))
}
res <- if (length(rows)) do.call(rbind, rows) else data.frame(analysis = character(0), variant = character(0), settings = character(0),
                                                              kind = character(0), message = character(0))
utils::write.table(res, out_file, sep = "\t", row.names = FALSE, quote = FALSE)
message("Errores de R: ", sum(res$kind == "R"), "; dibujo: ", sum(res$kind == "render"), "; Word/HTML: ",
        sum(res$kind %in% c("docx", "html")), "; avisos: ", sum(res$kind == "aviso"))
