# Análisis cualitativo: proyecto y operaciones -------------------------------------------
#
# Un proyecto cualitativo es una lista de datos sin funciones ni entornos, para
# poder guardarse en el archivo .comet (project_plain_data()):
#
#   docs        documentos: id, name, format, text, status, participant, memo,
#               added y attrs (valores de los atributos)
#   attributes  data.frame(name, type): atributos de los documentos o de sus
#               participantes ("text" o "number")
#   codes       libro de códigos: id, name, parent, color, levels, definition,
#               include, exclude, example, memo. El orden de la lista es el de
#               los códigos hermanos. Una categoría es un código que contiene
#               otros. Un código con `levels` es un código con escala (p. ej.,
#               intensidad: Baja, Media, Alta).
#   segments    data.frame(id, doc, start, end, memo, created, quote): segmentos
#               del texto, con posiciones en caracteres (desde 0; `end`,
#               excluido). `quote`: 1 si es una cita para el informe
#   codings     data.frame(segment, code, value): códigos de cada segmento;
#               `value` es el nivel (1, 2...) en los códigos con escala
#   link_types  tipos de relación: id, name, directed, definition, include,
#               exclude, example, memo
#   links       data.frame(id, from, to, type, memo, from_code, to_code, dx, dy):
#               relaciones entre segmentos (la evidencia en el texto).
#               `from_code` y `to_code`, a qué código de cada segmento se
#               refiere ("": sin especificar). `dx` y `dy`, dónde se ha puesto
#               la etiqueta a mano, respecto al punto medio de los dos
#               segmentos (NA: donde la coloque el programa)
#   code_links  data.frame(id, from, to, type, memo, dx, dy): relaciones entre
#               códigos, dibujadas en el mapa (la interpretación). `dx` y `dy`,
#               por dónde pasa la flecha si se ha movido a mano: distancia al
#               punto medio de los dos códigos, a lo largo de la recta que los
#               une y en perpendicular (NA: la curva del programa)
#   map         posición (x, y) en el mapa de los códigos que están en él
#   memo        memo del proyecto
#   diary       diario de investigación: list(id, created, edited, text)
#   summaries   data.frame(case, code, text): matriz de resúmenes. `case` es
#               "p:<participante>" o, sin participante, "d:<documento>"
#   matrix      columnas de la matriz: list(codes)
#   analysis    opciones de la pestaña Análisis
#   next_id     contador de identificadores
#
# Todo cambio pasa por quali_apply(q, op), una función pura: así la aplicación
# guarda el estado anterior para Deshacer y las pruebas no necesitan interfaz.
# La base de documentos por códigos no se guarda: se calcula (R/quali_export.R).

quali_statuses <- function() c("uncoded", "checked", "coding", "coded")

# Colores de los códigos: distinguibles y legibles como fondo claro del texto.
quali_palette <- function() c("#e3a92b", "#4f8fcc", "#5fa562", "#d2694e", "#8d6cc0", "#2fa3a0", "#d16f9f", "#8a7a5c",
                              "#7e9a2f", "#5b6fd0", "#c98a5a", "#6b7c8c")

quali_empty_segments <- function() data.frame(id = character(0), doc = character(0), start = integer(0), end = integer(0),
                                              memo = character(0), created = character(0), quote = integer(0), stringsAsFactors = FALSE)
quali_empty_codings <- function() data.frame(segment = character(0), code = character(0), value = integer(0), stringsAsFactors = FALSE)
quali_empty_links <- function() data.frame(id = character(0), from = character(0), to = character(0), type = character(0),
                                           memo = character(0), from_code = character(0), to_code = character(0), dx = numeric(0), dy = numeric(0), stringsAsFactors = FALSE)
quali_empty_summaries <- function() data.frame(case = character(0), code = character(0), text = character(0), stringsAsFactors = FALSE)
quali_empty_code_links <- function() quali_empty_links()[c("id", "from", "to", "type", "memo", "dx", "dy")]

#' Proyecto cualitativo vacío
#'
#' @param lang Idioma de los tipos de relación iniciales.
#' @export
quali_project <- function(lang = "es") {
  list(version = 1L, docs = list(),
       attributes = data.frame(name = character(0), type = character(0), stringsAsFactors = FALSE),
       codes = list(), segments = quali_empty_segments(), codings = quali_empty_codings(),
       link_types = list(r1 = quali_link_type_new("r1", tr("quali.link_directed", lang), TRUE),
                         r2 = quali_link_type_new("r2", tr("quali.link_mutual", lang), FALSE)),
       links = quali_empty_links(), code_links = quali_empty_code_links(), map = list(), memo = "", diary = list(),
       summaries = quali_empty_summaries(), matrix = list(), analysis = list(), next_id = 1L)
}

quali_link_type_new <- function(id, name, directed) list(id = id, name = name, directed = directed, definition = "", include = "", exclude = "",
                                                         example = "", memo = "")
quali_card_fields <- function() c("definition", "include", "exclude", "example", "memo")

quali_stop <- function(key) stop(errorCondition(key, class = "comet_quali", key = key))

quali_text <- function(x, max = 20000L) {
  x <- as.character(unlist(x))
  if (length(x) != 1 || is.na(x)) return("")
  substr(x, 1, max)
}
quali_line <- function(x) trimws(gsub("[[:space:]]+", " ", quali_text(x, 200L)))

# Texto normalizado: saltos de línea \n, sin caracteres de control y con las
# letras acentuadas en un solo carácter (los PDF y macOS las dan en dos).
quali_clean_text <- function(x) {
  x <- enc2utf8(paste(x, collapse = "\n"))
  x <- gsub("\r\n?", "\n", x)
  x <- gsub("\u00a0", " ", x, fixed = TRUE)
  x <- gsub("\t", " ", x, fixed = TRUE)
  # Guion opcional, espacio de ancho cero y marca de orden de bytes.
  for (ch in c("\u00ad", "\u200b", "\ufeff")) x <- gsub(ch, "", x, fixed = TRUE)
  x <- gsub("[\\x{01}-\\x{09}\\x{0b}-\\x{1f}]", "", x, perl = TRUE)
  comb <- list("\u0301" = c("aeiouAEIOU", "\u00e1\u00e9\u00ed\u00f3\u00fa\u00c1\u00c9\u00cd\u00d3\u00da"),
               "\u0300" = c("aeiouAEIOU", "\u00e0\u00e8\u00ec\u00f2\u00f9\u00c0\u00c8\u00cc\u00d2\u00d9"),
               "\u0308" = c("aeiouAEIOU", "\u00e4\u00eb\u00ef\u00f6\u00fc\u00c4\u00cb\u00cf\u00d6\u00dc"),
               "\u0302" = c("aeiouAEIOU", "\u00e2\u00ea\u00ee\u00f4\u00fb\u00c2\u00ca\u00ce\u00d4\u00db"),
               "\u0303" = c("naoNAO", "\u00f1\u00e3\u00f5\u00d1\u00c3\u00d5"), "\u0327" = c("cC", "\u00e7\u00c7"))
  for (m in names(comb)) {
    from <- strsplit(comb[[m]][1], "")[[1]]; to <- strsplit(comb[[m]][2], "")[[1]]
    for (i in seq_along(from)) x <- gsub(paste0(from[i], m), to[i], x, fixed = TRUE)
  }
  x <- gsub(" +\n", "\n", x)
  x <- gsub("\n{3,}", "\n\n", x)
  gsub("^[ \n]+|[ \n]+$", "", x)
}

# Palabras de cada texto. Se cuentan por líneas (buscar en un texto muy largo
# con tildes es lento) y se recuerdan, porque se muestran tras cada cambio.
quali_words_cache <- new.env(parent = emptyenv())
quali_words <- function(text) {
  vapply(text, function(x) {
    key <- rlang::hash(x)
    n <- quali_words_cache[[key]]
    if (is.null(n)) {
      m <- gregexpr("[\\p{L}\\p{N}]+(?:['\u2019-][\\p{L}\\p{N}]+)*", strsplit(x, "\n", fixed = TRUE)[[1]], perl = TRUE)
      n <- sum(vapply(m, function(z) sum(z > 0), 0L))
      quali_words_cache[[key]] <- n
    }
    n
  }, 0L, USE.NAMES = FALSE)
}

# Códigos: árbol ---------------------------------------------------------------------

# Códigos en el orden del árbol, con su profundidad: data.frame(id, depth).
quali_tree <- function(q) {
  ids <- names(q$codes)
  if (!length(ids)) return(data.frame(id = character(0), depth = integer(0), stringsAsFactors = FALSE))
  parent <- vapply(q$codes, `[[`, "", "parent")
  out_id <- character(0); out_d <- integer(0)
  walk <- function(p, d) for (i in ids[parent == p]) {
    out_id <<- c(out_id, i); out_d <<- c(out_d, d)
    walk(i, d + 1L)
  }
  walk("", 0L)
  data.frame(id = out_id, depth = out_d, stringsAsFactors = FALSE)
}

# El código y todos los que contiene.
quali_descendants <- function(q, id) {
  parent <- vapply(q$codes, `[[`, "", "parent")
  out <- id; new <- id
  while (length(new)) {
    new <- setdiff(names(q$codes)[parent %in% new], out)
    out <- c(out, new)
  }
  out
}

quali_new_id <- function(q, prefix) list(id = paste0(prefix, q$next_id), next_id = q$next_id + 1L)

quali_levels <- function(x) {
  x <- vapply(as.list(unlist(x)), quali_line, "")
  unique(x[nzchar(x)])
}

quali_color <- function(x, default) if (is.character(x) && length(x) == 1 && grepl("^#[0-9a-fA-F]{6}$", x)) tolower(x) else default

quali_sibling_name <- function(q, name, parent, except = "") {
  any(vapply(q$codes, function(k) k$id != except && k$parent == parent && tolower(k$name) == tolower(name), TRUE))
}

quali_add_code <- function(q, name, parent = "", color = NULL, levels = NULL, definition = "") {
  name <- quali_line(name); parent <- quali_line(parent)
  if (!nzchar(name)) quali_stop("quali.err_name")
  if (nzchar(parent) && !parent %in% names(q$codes)) parent <- ""
  if (quali_sibling_name(q, name, parent)) quali_stop("quali.err_code_exists")
  nid <- quali_new_id(q, "c"); q$next_id <- nid$next_id
  # Sin color elegido: el de la categoría o el siguiente de la paleta.
  tops <- sum(vapply(q$codes, function(k) k$parent == "", TRUE))
  def <- if (nzchar(parent)) q$codes[[parent]]$color else quali_palette()[tops %% length(quali_palette()) + 1]
  q$codes[[nid$id]] <- list(id = nid$id, name = name, parent = parent, color = quali_color(color, def),
                            levels = quali_levels(levels), definition = quali_text(definition), include = "", exclude = "",
                            example = "", memo = "")
  list(q = q, id = nid$id)
}

# Un segmento sin códigos, memo, relaciones ni marca de cita deja de existir.
quali_prune <- function(q) {
  s <- q$segments
  keep <- s$id %in% q$codings$segment | nzchar(s$memo) | s$quote %in% 1L | s$id %in% c(q$links$from, q$links$to)
  q$segments <- s[keep, , drop = FALSE]
  q
}

quali_drop_segments <- function(q, ids) {
  q$segments <- q$segments[!q$segments$id %in% ids, , drop = FALSE]
  q$codings <- q$codings[!q$codings$segment %in% ids, , drop = FALSE]
  q$links <- q$links[!(q$links$from %in% ids | q$links$to %in% ids), , drop = FALSE]
  q
}

# Coherencia tras quitar códigos, segmentos o codificaciones: fuera del mapa los
# códigos que ya no existen, y sin especificar los códigos de una relación que
# su segmento ya no tiene.
quali_tidy <- function(q) {
  ids <- names(q$codes)
  q$map <- q$map[names(q$map) %in% ids]
  l <- q$code_links
  q$code_links <- l[l$from %in% ids & l$to %in% ids & l$type %in% names(q$link_types), , drop = FALSE]
  has <- paste(q$codings$segment, q$codings$code)
  l <- q$links
  l$from_code[!paste(l$from, l$from_code) %in% has] <- ""
  l$to_code[!paste(l$to, l$to_code) %in% has] <- ""
  q$links <- l
  # Resúmenes vacíos, de códigos que ya no existen o de casos sin documentos.
  s <- q$summaries
  q$summaries <- s[nzchar(s$text) & s$code %in% ids & s$case %in% quali_case_of(q), , drop = FALSE]
  for (nm in c("segments", "codings", "links", "code_links", "summaries")) rownames(q[[nm]]) <- NULL
  q
}

# Caso de cada documento: su participante o, si no se indica, el documento.
quali_case_of <- function(q) {
  vapply(q$docs, function(d) if (nzchar(d$participant)) paste0("p:", d$participant) else paste0("d:", d$id), "")
}

# Casos en el orden de los documentos: data.frame(case, label).
quali_cases <- function(q) {
  k <- quali_case_of(q)
  d <- data.frame(case = unname(k), label = vapply(q$docs, function(d) if (nzchar(d$participant)) d$participant else d$name, ""), stringsAsFactors = FALSE)
  d <- d[!duplicated(d$case), , drop = FALSE]
  rownames(d) <- NULL
  d
}

# ¿Hay algún participante con varios documentos? Solo entonces contar por
# documentos o por participantes da resultados distintos.
quali_multi <- function(q) {
  p <- vapply(q$docs, `[[`, "", "participant")
  anyDuplicated(p[nzchar(p)]) > 0
}

# Lo que hay en dos resúmenes se une en uno.
quali_join_summaries <- function(s) {
  key <- paste(s$case, s$code, sep = "\r")
  if (!anyDuplicated(key)) return(s)
  s$text <- vapply(key, function(k) paste(unique(s$text[key == k]), collapse = "\n"), "", USE.NAMES = FALSE)
  s[!duplicated(key), , drop = FALSE]
}

# Al cambiar el participante de un documento, sus resúmenes van con él, salvo
# que el participante anterior siga teniendo otros documentos.
quali_move_case <- function(q, old, new) {
  if (old == new || old %in% quali_case_of(q)) return(q)
  q$summaries$case[q$summaries$case == old] <- new
  q$summaries <- quali_join_summaries(q$summaries)
  q
}

quali_set_participant <- function(q, id, value) {
  old <- quali_case_of(q)[[id]]
  q$docs[[id]]$participant <- quali_line(value)
  quali_move_case(q, old, quali_case_of(q)[[id]])
}

# Quita las relaciones repetidas (tras fusionar tipos), en segmentos o en el mapa.
quali_dedup_links <- function(q, l) {
  keep <- rep(TRUE, nrow(l))
  for (i in seq_len(nrow(l))[-1]) {
    b <- l[seq_len(i - 1), , drop = FALSE][keep[seq_len(i - 1)], , drop = FALSE]
    if (any(quali_same_link(q, b, l$from[i], l$to[i], l$type[i]))) keep[i] <- FALSE
  }
  l[keep, , drop = FALSE]
}

# Añade varios segmentos con el mismo código (R/quali_text.R, búsqueda).
quali_code_many <- function(q, op) {
  if (!length(op$items)) quali_stop("quali.err_segment")
  code <- quali_line(op$code)
  if (!nzchar(code)) { r <- quali_add_code(q, op$new_code, op$parent %||% ""); q <- r$q; code <- r$id }
  for (i in op$items) q <- quali_apply(q, list(type = "segment_code", doc = i$doc, start = i$start, end = i$end, code = code, value = op$value))$q
  list(q = q, id = code)
}

# ¿Ya existe esa relación? En las bidireccionales, también al revés.
quali_same_link <- function(q, l, from, to, type) {
  l$type == type & ((l$from == from & l$to == to) | (!q$link_types[[type]]$directed & l$from == to & l$to == from))
}

# Tipo de una relación nueva: uno existente o, con `new_type`, uno que se crea.
quali_link_type <- function(q, op) {
  type <- quali_line(op$link_type)
  if (!nzchar(type)) {
    r <- quali_apply(q, list(type = "link_type_add", name = op$new_type, directed = op$directed))
    q <- r$q; type <- r$id
  }
  if (!type %in% names(q$link_types)) quali_stop("quali.err_link")
  list(q = q, type = type)
}

# Nivel válido de un código con escala (NA: sin indicar).
quali_value <- function(q, code, value) {
  k <- length(q$codes[[code]]$levels)
  v <- suppressWarnings(as.integer(unlist(value)))
  if (!k || length(v) != 1 || is.na(v) || v < 1 || v > k) NA_integer_ else v
}

quali_set_coding <- function(q, segment, code, value = NA) {
  if (!code %in% names(q$codes)) quali_stop("quali.err_code")
  v <- quali_value(q, code, value)
  hit <- which(q$codings$segment == segment & q$codings$code == code)
  if (length(hit)) q$codings$value[hit] <- v
  else q$codings[nrow(q$codings) + 1L, ] <- list(segment, code, v)
  q
}

quali_add_document <- function(q, name, text, format = "txt", participant = "", attrs = list(), status = "uncoded") {
  text <- quali_clean_text(text)
  if (!nzchar(text)) quali_stop("quali.err_empty_doc")
  name <- quali_line(name)
  if (!nzchar(name)) name <- "Documento"
  used <- vapply(q$docs, `[[`, "", "name")
  name <- utils::tail(make.unique(c(unname(used), name), sep = " "), 1)
  nid <- quali_new_id(q, "d"); q$next_id <- nid$next_id
  q$docs[[nid$id]] <- list(id = nid$id, name = name, format = quali_line(format), text = text, status = status,
                           participant = quali_line(participant), memo = "", added = format(Sys.time(), "%Y-%m-%d"),
                           attrs = lapply(attrs, quali_line))
  list(q = q, id = nid$id)
}

#' Aplica un cambio a un proyecto cualitativo
#'
#' @param q Proyecto ([quali_project()]).
#' @param op Lista con `type` (p. ej., `"doc_add"`, `"code_add"`,
#'   `"segment_code"` o `"link_add"`) y los datos del cambio.
#' @return Lista con el proyecto nuevo (`q`) y el identificador (`id`) del
#'   elemento creado, si lo hay. Un cambio imposible da un error de clase
#'   `comet_quali`.
#' @export
quali_apply <- function(q, op) {
  id <- quali_line(op$id)
  need <- function(set, key) if (!id %in% set) quali_stop(key)
  out <- NULL
  switch(quali_line(op$type),
    # Documentos
    doc_add = {
      r <- quali_add_document(q, op$name, op$text, op$format %||% "txt", op$participant %||% "", op$attrs %||% list())
      q <- r$q; out <- r$id
    },
    doc_update = {
      need(names(q$docs), "quali.err_doc")
      d <- q$docs[[id]]
      if (!is.null(op$name)) {
        nm <- quali_line(op$name)
        if (!nzchar(nm)) quali_stop("quali.err_name")
        if (nm %in% vapply(q$docs[names(q$docs) != id], `[[`, "", "name")) quali_stop("quali.err_doc_exists")
        d$name <- nm
      }
      if (!is.null(op$status) && isTRUE(op$status %in% quali_statuses())) d$status <- op$status
      if (!is.null(op$memo)) d$memo <- quali_text(op$memo)
      if (!is.null(op$text)) {
        tx <- quali_clean_text(op$text)
        if (!nzchar(tx)) quali_stop("quali.err_empty_doc")
        # Con segmentos, se recolocan sobre el texto corregido.
        q <- quali_retext(q, id, tx, isTRUE(op$force))
        d$text <- tx
      }
      q$docs[[id]] <- d
      if (!is.null(op$participant)) q <- quali_set_participant(q, id, op$participant)
    },
    doc_attr = {
      need(names(q$docs), "quali.err_doc")
      nm <- quali_line(op$name)
      i <- match(nm, q$attributes$name)
      if (is.na(i)) quali_stop("quali.err_attr")
      v <- quali_line(op$value)
      if (q$attributes$type[i] == "number" && nzchar(v)) {
        num <- parse_numbers(v)
        if (is.na(num)) quali_stop("quali.err_number")
        v <- format(num, digits = 15, trim = TRUE)
      }
      q$docs[[id]]$attrs[[nm]] <- if (nzchar(v)) v else NULL
    },
    doc_delete = {
      need(names(q$docs), "quali.err_doc")
      q <- quali_drop_segments(q, q$segments$id[q$segments$doc == id])
      q$docs[[id]] <- NULL
    },
    # Participantes: en todos los documentos del caso (quali_cases())
    case_attr = {
      ids <- names(q$docs)[quali_case_of(q) == quali_text(op$case, 300L)]
      if (!length(ids)) quali_stop("quali.err_doc")
      for (d in ids) q <- quali_apply(q, list(type = "doc_attr", id = d, name = op$name, value = op$value))$q
    },
    case_rename = {
      ids <- names(q$docs)[quali_case_of(q) == quali_text(op$case, 300L)]
      if (!length(ids)) quali_stop("quali.err_doc")
      for (d in ids) q$docs[[d]]$participant <- quali_line(op$participant)
      q <- quali_move_case(q, quali_text(op$case, 300L), quali_case_of(q)[[ids[1]]])
    },
    # Matriz de resúmenes
    summary_set = {
      case <- quali_text(op$case, 300L); code <- quali_line(op$code)
      if (!case %in% quali_case_of(q)) quali_stop("quali.err_doc")
      if (!code %in% names(q$codes)) quali_stop("quali.err_code")
      s <- q$summaries
      hit <- which(s$case == case & s$code == code)
      if (length(hit)) s$text[hit] <- quali_text(op$text) else s[nrow(s) + 1L, ] <- list(case, code, quali_text(op$text))
      q$summaries <- s
    },
    matrix_codes = q$matrix <- list(codes = intersect(quali_tree(q)$id, as.character(unlist(op$codes)))),
    # Diario de investigación
    diary_add = {
      if (!nzchar(trimws(quali_text(op$text)))) quali_stop("quali.err_empty_note")
      nid <- quali_new_id(q, "n"); q$next_id <- nid$next_id; out <- nid$id
      q$diary[[out]] <- list(id = out, created = format(Sys.time(), "%Y-%m-%d %H:%M"), edited = "", text = quali_text(op$text))
    },
    diary_update = {
      need(names(q$diary), "quali.err_note")
      if (!nzchar(trimws(quali_text(op$text)))) quali_stop("quali.err_empty_note")
      # La fecha no se cambia: si se corrige, consta cuándo.
      if (!identical(q$diary[[id]]$text, quali_text(op$text))) {
        q$diary[[id]]$text <- quali_text(op$text); q$diary[[id]]$edited <- format(Sys.time(), "%Y-%m-%d %H:%M")
      }
    },
    diary_delete = { need(names(q$diary), "quali.err_note"); q$diary[[id]] <- NULL },
    # Atributos
    attr_add = {
      nm <- quali_line(op$name)
      if (!nzchar(nm)) quali_stop("quali.err_name")
      if (tolower(nm) %in% tolower(q$attributes$name)) quali_stop("quali.err_attr_exists")
      q$attributes[nrow(q$attributes) + 1L, ] <- list(nm, if (identical(op$kind, "number")) "number" else "text")
    },
    attr_delete = {
      nm <- quali_line(op$name)
      q$attributes <- q$attributes[q$attributes$name != nm, , drop = FALSE]
      q$docs <- lapply(q$docs, function(d) { d$attrs[[nm]] <- NULL; d })
    },
    # Libro de códigos
    code_add = {
      r <- quali_add_code(q, op$name, op$parent %||% "", op$color, op$levels, op$definition %||% "")
      q <- r$q; out <- r$id
    },
    code_update = {
      need(names(q$codes), "quali.err_code")
      k <- q$codes[[id]]
      if (!is.null(op$name)) {
        nm <- quali_line(op$name)
        if (!nzchar(nm)) quali_stop("quali.err_name")
        if (quali_sibling_name(q, nm, k$parent, id)) quali_stop("quali.err_code_exists")
        k$name <- nm
      }
      if (!is.null(op$color)) k$color <- quali_color(op$color, k$color)
      for (f in quali_card_fields()) if (!is.null(op[[f]])) k[[f]] <- quali_text(op[[f]])
      if ("levels" %in% names(op)) {
        lv <- quali_levels(op$levels)
        # Al cambiar la escala, cada segmento conserva su nivel si sigue
        # existiendo (por su nombre); si solo se cambian los nombres (mismo
        # número de niveles), por su posición.
        old <- k$levels; hit <- q$codings$code == id
        if (length(lv) != length(old)) q$codings$value[hit] <- match(old[q$codings$value[hit]], lv)
        k$levels <- lv
      }
      q$codes[[id]] <- k
    },
    code_move = {
      need(names(q$codes), "quali.err_code")
      parent <- quali_line(op$parent); before <- quali_line(op$before)
      if (nzchar(parent) && (!parent %in% names(q$codes) || parent %in% quali_descendants(q, id))) quali_stop("quali.err_move")
      if (quali_sibling_name(q, q$codes[[id]]$name, parent, id)) quali_stop("quali.err_code_exists")
      k <- q$codes[[id]]; k$parent <- parent
      rest <- q$codes[names(q$codes) != id]
      pos <- if (nzchar(before) && before %in% names(rest)) match(before, names(rest)) - 1L else length(rest)
      q$codes <- append(rest, stats::setNames(list(k), id), after = pos)
    },
    code_merge = {
      need(names(q$codes), "quali.err_code")
      to <- quali_line(op$to)
      if (!to %in% names(q$codes) || to == id || to %in% quali_descendants(q, id)) quali_stop("quali.err_merge")
      cd <- q$codings
      hit <- which(cd$code == id)
      # Un segmento con los dos códigos conserva el nivel del de destino.
      dup <- cd$segment[hit] %in% cd$segment[cd$code == to]
      lv <- if (identical(q$codes[[id]]$levels, q$codes[[to]]$levels)) cd$value[hit] else rep(NA_integer_, length(hit))
      cd$value[hit] <- lv; cd$code[hit] <- to
      if (any(dup)) cd <- cd[-hit[dup], , drop = FALSE]
      q$codings <- cd
      # Los que contenía pasan al de destino (con otro nombre si se repite).
      for (ch in names(q$codes)) if (q$codes[[ch]]$parent == id) {
        nm <- q$codes[[ch]]$name; i <- 2L
        while (quali_sibling_name(q, nm, to, ch)) { nm <- paste0(q$codes[[ch]]$name, " (", i, ")"); i <- i + 1L }
        q$codes[[ch]]$name <- nm; q$codes[[ch]]$parent <- to
      }
      # Relaciones de los segmentos y del mapa, al código de destino.
      q$links$from_code[q$links$from_code == id] <- to
      q$links$to_code[q$links$to_code == id] <- to
      l <- q$code_links
      l[l$from == id | l$to == id, c("dx", "dy")] <- NA_real_
      l$from[l$from == id] <- to; l$to[l$to == id] <- to
      l <- l[l$from != l$to, , drop = FALSE]
      q$code_links <- l[!duplicated(l[c("from", "to", "type")]), , drop = FALSE]
      if (is.null(q$map[[to]]) && !is.null(q$map[[id]])) q$map[[to]] <- q$map[[id]]
      q$summaries$code[q$summaries$code == id] <- to
      q$summaries <- quali_join_summaries(q$summaries)
      q$matrix$codes[q$matrix$codes == id] <- to
      q$matrix$codes <- unique(q$matrix$codes)
      memo <- c(q$codes[[to]]$memo, q$codes[[id]]$memo)
      q$codes[[to]]$memo <- paste(memo[nzchar(memo)], collapse = "\n")
      q$codes[[id]] <- NULL
      out <- to
    },
    # Dividir: códigos nuevos dentro del original, que queda como categoría.
    # `parts`: lista de list(name, segments). Los segmentos sin repartir siguen
    # en el original.
    code_split = {
      need(names(q$codes), "quali.err_code")
      parts <- Filter(function(p) nzchar(quali_line(p$name)), op$parts)
      if (!length(parts)) quali_stop("quali.err_split")
      own <- q$codings$segment[q$codings$code == id]
      moved <- unlist(lapply(parts, function(p) as.character(unlist(p$segments))))
      if (anyDuplicated(moved) || !all(moved %in% own)) quali_stop("quali.err_segment")
      for (p in parts) {
        r <- quali_add_code(q, p$name, id, levels = q$codes[[id]]$levels)
        q <- r$q
        sg <- as.character(unlist(p$segments))
        q$codings$code[q$codings$code == id & q$codings$segment %in% sg] <- r$id
        q$links$from_code[q$links$from_code == id & q$links$from %in% sg] <- r$id
        q$links$to_code[q$links$to_code == id & q$links$to %in% sg] <- r$id
      }
      out <- id
    },
    code_delete = {
      need(names(q$codes), "quali.err_code")
      gone <- quali_descendants(q, id)
      q$codes <- q$codes[!names(q$codes) %in% gone]
      q$codings <- q$codings[!q$codings$code %in% gone, , drop = FALSE]
      q <- quali_prune(q)
    },
    # Segmentos
    segment_code = {
      doc <- quali_line(op$doc)
      if (!doc %in% names(q$docs)) quali_stop("quali.err_doc")
      st <- suppressWarnings(as.integer(op$start)); en <- suppressWarnings(as.integer(op$end))
      n <- nchar(q$docs[[doc]]$text)
      if (length(st) != 1 || length(en) != 1 || is.na(st) || is.na(en) || st < 0 || en > n || st >= en) quali_stop("quali.err_segment")
      code <- quali_line(op$code)
      if (!nzchar(code) && nzchar(quali_line(op$new_code))) {
        r <- quali_add_code(q, op$new_code, op$parent %||% "")
        q <- r$q; code <- r$id
      }
      memo <- quali_text(op$memo)
      if (!nzchar(code) && !nzchar(memo)) quali_stop("quali.err_code")
      hit <- which(q$segments$doc == doc & q$segments$start == st & q$segments$end == en)
      if (length(hit)) out <- q$segments$id[hit[1]]
      else {
        nid <- quali_new_id(q, "s"); q$next_id <- nid$next_id; out <- nid$id
        q$segments[nrow(q$segments) + 1L, ] <- list(out, doc, st, en, "", format(Sys.time(), "%Y-%m-%d %H:%M"), 0L)
      }
      if (nzchar(memo)) q$segments$memo[q$segments$id == out] <- memo
      if (nzchar(code)) q <- quali_set_coding(q, out, code, op$value)
      # Al empezar a codificar, el documento pasa a «En codificación».
      if (q$docs[[doc]]$status %in% c("uncoded", "checked")) q$docs[[doc]]$status <- "coding"
    },
    segment_add_code = {
      need(q$segments$id, "quali.err_segment")
      code <- quali_line(op$code)
      if (!nzchar(code)) { r <- quali_add_code(q, op$new_code, op$parent %||% ""); q <- r$q; code <- r$id }
      q <- quali_set_coding(q, id, code, op$value); out <- id
    },
    segment_remove_code = {
      need(q$segments$id, "quali.err_segment")
      q$codings <- q$codings[!(q$codings$segment == id & q$codings$code == quali_line(op$code)), , drop = FALSE]
      q <- quali_prune(q); out <- id
    },
    segment_memo = {
      need(q$segments$id, "quali.err_segment")
      q$segments$memo[q$segments$id == id] <- quali_text(op$memo)
      q <- quali_prune(q); out <- id
    },
    segments_code = { r <- quali_code_many(q, op); q <- r$q; out <- r$id },
    segment_quote = {
      need(q$segments$id, "quali.err_segment")
      q$segments$quote[q$segments$id == id] <- as.integer(isTRUE(op$on))
      q <- quali_prune(q); out <- id
    },
    segment_delete = { need(q$segments$id, "quali.err_segment"); q <- quali_drop_segments(q, id) },
    # Relaciones
    link_add = {
      from <- quali_line(op$from); to <- quali_line(op$to)
      if (!all(c(from, to) %in% q$segments$id) || from == to) quali_stop("quali.err_link")
      r <- quali_link_type(q, op); q <- r$q; type <- r$type
      l <- q$links
      same <- quali_same_link(q, l, from, to, type)
      if (any(same)) quali_stop("quali.err_link_exists")
      nid <- quali_new_id(q, "l"); q$next_id <- nid$next_id; out <- nid$id
      q$links[nrow(l) + 1L, ] <- list(out, from, to, type, "", quali_line(op$from_code), quali_line(op$to_code), NA_real_, NA_real_)
    },
    link_update = {
      need(q$links$id, "quali.err_link")
      i <- match(id, q$links$id)
      if (!is.null(op$link_type) || !is.null(op$new_type)) { r <- quali_link_type(q, op); q <- r$q; q$links$type[i] <- r$type }
      if (!is.null(op$memo)) q$links$memo[i] <- quali_text(op$memo)
      for (f in c("from_code", "to_code")) if (!is.null(op[[f]])) q$links[[f]][i] <- quali_line(op[[f]])
      if (isTRUE(op$reverse)) q$links[i, c("from", "to", "from_code", "to_code")] <- q$links[i, c("to", "from", "to_code", "from_code")]
      if (any(quali_same_link(q, q$links[-i, , drop = FALSE], q$links$from[i], q$links$to[i], q$links$type[i]))) quali_stop("quali.err_link_exists")
    },
    # Etiqueta puesta a mano; sin `dx` y `dy`, vuelve a colocarla el programa.
    link_place = {
      need(q$links$id, "quali.err_link")
      q$links[q$links$id == id, c("dx", "dy")] <- quali_offset(op)
    },
    link_delete = {
      need(q$links$id, "quali.err_link")
      q$links <- q$links[q$links$id != id, , drop = FALSE]
      q <- quali_prune(q)
    },
    # Mapa de códigos: posiciones y relaciones entre códigos
    map_place = {
      for (p in op$places) {
        k <- quali_line(p$id); xy <- suppressWarnings(as.numeric(c(p$x, p$y)))
        if (k %in% names(q$codes) && length(xy) == 2 && all(is.finite(xy))) q$map[[k]] <- round(pmin(6000, pmax(0, xy)), 1)
      }
    },
    map_add = {
      ids <- intersect(as.character(unlist(op$ids)), names(q$codes))
      q$map <- quali_map_add(q, setdiff(ids, names(q$map)))
    },
    map_remove = {
      ids <- as.character(unlist(op$ids))
      q$map <- q$map[!names(q$map) %in% ids]
      q$code_links <- q$code_links[!(q$code_links$from %in% ids | q$code_links$to %in% ids), , drop = FALSE]
    },
    # Con los códigos en otro sitio, las flechas vuelven a su curva.
    map_layout = {
      q$map <- quali_map_layout(q, names(q$map))
      q$code_links$dx <- q$code_links$dy <- rep(NA_real_, nrow(q$code_links))
    },
    code_link_add = {
      from <- quali_line(op$from); to <- quali_line(op$to)
      if (!all(c(from, to) %in% names(q$codes)) || from == to) quali_stop("quali.err_link")
      r <- quali_link_type(q, op); q <- r$q
      if (any(quali_same_link(q, q$code_links, from, to, r$type))) quali_stop("quali.err_code_link_exists")
      nid <- quali_new_id(q, "m"); q$next_id <- nid$next_id; out <- nid$id
      q$code_links[nrow(q$code_links) + 1L, ] <- list(out, from, to, r$type, quali_text(op$memo), NA_real_, NA_real_)
      q$map <- quali_map_add(q, setdiff(c(from, to), names(q$map)))
    },
    code_link_update = {
      need(q$code_links$id, "quali.err_link")
      i <- match(id, q$code_links$id)
      if (!is.null(op$link_type) || !is.null(op$new_type)) { r <- quali_link_type(q, op); q <- r$q; q$code_links$type[i] <- r$type }
      if (!is.null(op$memo)) q$code_links$memo[i] <- quali_text(op$memo)
      if (isTRUE(op$reverse)) {
        q$code_links[i, c("from", "to")] <- q$code_links[i, c("to", "from")]
        q$code_links[i, c("dx", "dy")] <- -q$code_links[i, c("dx", "dy")]
      }
      l <- q$code_links
      if (any(quali_same_link(q, l[-i, , drop = FALSE], l$from[i], l$to[i], l$type[i]))) quali_stop("quali.err_code_link_exists")
    },
    # Flecha movida a mano; sin `dx` y `dy`, vuelve a su curva.
    code_link_place = {
      need(q$code_links$id, "quali.err_link")
      q$code_links[q$code_links$id == id, c("dx", "dy")] <- quali_offset(op)
    },
    code_link_delete = {
      need(q$code_links$id, "quali.err_link")
      q$code_links <- q$code_links[q$code_links$id != id, , drop = FALSE]
    },
    # Seudonimizar: `pairs`, lista de list(from, to) (R/quali_pseudo.R)
    pseudonymize = q <- quali_pseudonymize(q, op$pairs),
    link_type_add = {
      nm <- quali_line(op$name)
      if (!nzchar(nm)) quali_stop("quali.err_name")
      if (tolower(nm) %in% tolower(vapply(q$link_types, `[[`, "", "name"))) quali_stop("quali.err_type_exists")
      nid <- quali_new_id(q, "r"); q$next_id <- nid$next_id; out <- nid$id
      # r1 y r2 son los iniciales: los nuevos no pueden repetirlos.
      while (out %in% names(q$link_types)) { nid <- quali_new_id(q, "r"); q$next_id <- nid$next_id; out <- nid$id }
      q$link_types[[out]] <- quali_link_type_new(out, nm, !identical(op$directed, FALSE))
    },
    link_type_update = {
      need(names(q$link_types), "quali.err_link")
      if (!is.null(op$name)) {
        nm <- quali_line(op$name)
        others <- vapply(q$link_types[names(q$link_types) != id], `[[`, "", "name")
        if (!nzchar(nm)) quali_stop("quali.err_name")
        if (tolower(nm) %in% tolower(others)) quali_stop("quali.err_type_exists")
        q$link_types[[id]]$name <- nm
      }
      if (!is.null(op$directed)) q$link_types[[id]]$directed <- isTRUE(op$directed)
      for (f in quali_card_fields()) if (!is.null(op[[f]])) q$link_types[[id]][[f]] <- quali_text(op[[f]])
    },
    link_type_merge = {
      need(names(q$link_types), "quali.err_link")
      to <- quali_line(op$to)
      if (!to %in% names(q$link_types) || to == id) quali_stop("quali.err_type_merge")
      for (nm in c("links", "code_links")) {
        q[[nm]]$type[q[[nm]]$type == id] <- to
        q[[nm]] <- quali_dedup_links(q, q[[nm]])
      }
      memo <- c(q$link_types[[to]]$memo, q$link_types[[id]]$memo)
      q$link_types[[to]]$memo <- paste(memo[nzchar(memo)], collapse = "\n")
      q$link_types[[id]] <- NULL
      out <- to
    },
    # Dividir: tipos nuevos con las relaciones elegidas (de los textos y del
    # mapa). `parts`: lista de list(name, links). Las demás siguen en el tipo.
    link_type_split = {
      need(names(q$link_types), "quali.err_link")
      parts <- Filter(function(p) nzchar(quali_line(p$name)), op$parts)
      if (!length(parts)) quali_stop("quali.err_type_split")
      own <- c(q$links$id[q$links$type == id], q$code_links$id[q$code_links$type == id])
      moved <- unlist(lapply(parts, function(p) as.character(unlist(p$links))))
      if (anyDuplicated(moved) || !all(moved %in% own)) quali_stop("quali.err_link")
      for (p in parts) {
        r <- quali_apply(q, list(type = "link_type_add", name = p$name, directed = q$link_types[[id]]$directed))
        q <- r$q
        for (nm in c("links", "code_links")) q[[nm]]$type[q[[nm]]$id %in% as.character(unlist(p$links))] <- r$id
      }
      out <- id
    },
    link_type_delete = {
      need(names(q$link_types), "quali.err_link")
      q$link_types[[id]] <- NULL
      q$links <- q$links[q$links$type != id, , drop = FALSE]
      q <- quali_prune(q)
    },
    memo = q$memo <- quali_text(op$memo, 100000L),
    quali_stop("quali.err_unknown"))
  list(q = quali_tidy(q), id = out)
}

# Desplazamiento de una operación (dx, dy), o NA si no lo trae.
quali_offset <- function(op) {
  xy <- suppressWarnings(as.numeric(c(op$dx %||% NA, op$dy %||% NA)))
  if (length(xy) != 2 || !all(is.finite(xy))) xy <- c(NA_real_, NA_real_)
  as.list(round(pmin(4000, pmax(-4000, xy)), 1))
}

# Proyecto leído de un archivo: se comprueba la estructura y se descarta lo que
# no encaja. NULL si no es un proyecto cualitativo.
quali_validate <- function(q) {
  if (!is.list(q) || !is.list(q$docs) || !is.list(q$codes)) return(NULL)
  chr <- function(x) is.character(x) && length(x) == 1 && !is.na(x)
  base <- quali_project()
  frame <- function(x, like) {
    if (!is.data.frame(x)) return(like)
    # Columnas que no tenían los proyectos de entregas anteriores.
    later <- list(from_code = "", to_code = "", quote = 0L, dx = NA_real_, dy = NA_real_)
    for (nm in intersect(names(later), setdiff(names(like), names(x)))) x[[nm]] <- rep(later[[nm]], nrow(x))
    if (!all(names(like) %in% names(x))) return(like)
    x <- x[names(like)]
    for (nm in names(like)) {
      if (is.integer(like[[nm]])) x[[nm]] <- suppressWarnings(as.integer(x[[nm]]))
      else if (is.numeric(like[[nm]])) x[[nm]] <- suppressWarnings(as.numeric(x[[nm]])) else x[[nm]] <- as.character(x[[nm]])
      if (is.character(x[[nm]])) x[[nm]][is.na(x[[nm]])] <- ""
    }
    x
  }
  docs <- Filter(function(d) is.list(d) && chr(d$id) && chr(d$name) && chr(d$text), q$docs)
  docs <- lapply(docs, function(d) {
    list(id = d$id, name = d$name, format = if (chr(d$format)) d$format else "txt", text = d$text,
         status = if (isTRUE(d$status %in% quali_statuses())) d$status else "uncoded",
         participant = if (chr(d$participant)) d$participant else "", memo = if (chr(d$memo)) d$memo else "",
         added = if (chr(d$added)) d$added else "", attrs = if (is.list(d$attrs)) Filter(chr, d$attrs) else list())
  })
  names(docs) <- vapply(docs, `[[`, "", "id")
  codes <- Filter(function(k) is.list(k) && chr(k$id) && chr(k$name), q$codes)
  codes <- lapply(codes, function(k) {
    f <- function(x) if (chr(x)) x else ""
    list(id = k$id, name = k$name, parent = f(k$parent), color = quali_color(k$color, quali_palette()[1]),
         levels = quali_levels(k$levels), definition = f(k$definition), include = f(k$include), exclude = f(k$exclude),
         example = f(k$example), memo = f(k$memo))
  })
  names(codes) <- vapply(codes, `[[`, "", "id")
  for (i in names(codes)) if (!codes[[i]]$parent %in% names(codes)) codes[[i]]$parent <- ""
  types <- Filter(function(t) is.list(t) && chr(t$id) && chr(t$name), if (is.list(q$link_types)) q$link_types else list())
  types <- lapply(types, function(t) {
    out <- quali_link_type_new(t$id, t$name, !identical(t$directed, FALSE))
    for (f in quali_card_fields()) if (chr(t[[f]])) out[[f]] <- t[[f]]
    out
  })
  names(types) <- vapply(types, `[[`, "", "id")
  out <- base
  out$docs <- docs[!duplicated(names(docs))]; out$codes <- codes[!duplicated(names(codes))]
  # Un código que cuelga de sí mismo (archivo dañado) quedaría fuera del árbol.
  lost <- setdiff(names(out$codes), quali_tree(out)$id)
  for (i in lost) out$codes[[i]]$parent <- ""
  out$link_types <- types[!duplicated(names(types))]
  at <- frame(q$attributes, base$attributes)
  at$type[at$type != "number"] <- "text"
  out$attributes <- at[nzchar(at$name) & !duplicated(at$name), , drop = FALSE]
  s <- frame(q$segments, base$segments)
  len <- vapply(out$docs, function(d) nchar(d$text), 0L)
  ok <- s$doc %in% names(len) & !is.na(s$start) & !is.na(s$end) & !duplicated(s$id)
  ok[ok] <- s$start[ok] >= 0 & s$end[ok] > s$start[ok] & s$end[ok] <= len[s$doc[ok]]
  s$quote[is.na(s$quote)] <- 0L
  out$segments <- s[ok, , drop = FALSE]
  cd <- frame(q$codings, base$codings)
  cd <- cd[cd$segment %in% out$segments$id & cd$code %in% names(out$codes), , drop = FALSE]
  cd <- cd[!duplicated(cd[c("segment", "code")]), , drop = FALSE]
  if (nrow(cd)) cd$value <- vapply(seq_len(nrow(cd)), function(i) quali_value(out, cd$code[i], cd$value[i]), 0L)
  out$codings <- cd
  l <- frame(q$links, base$links)
  out$links <- l[l$from %in% out$segments$id & l$to %in% out$segments$id & l$type %in% names(out$link_types) & l$from != l$to &
                   !duplicated(l$id), , drop = FALSE]
  m <- frame(q$code_links, base$code_links)
  out$code_links <- m[m$from != m$to & !duplicated(m$id), , drop = FALSE]
  if (is.list(q$map)) {
    pos <- lapply(q$map, function(p) suppressWarnings(as.numeric(unlist(p))))
    out$map <- Filter(function(p) length(p) == 2 && all(is.finite(p)), pos)
  }
  if (chr(q$memo)) out$memo <- q$memo
  if (is.list(q$analysis)) out$analysis <- q$analysis
  notes <- Filter(function(n) is.list(n) && chr(n$id) && chr(n$text), if (is.list(q$diary)) q$diary else list())
  notes <- lapply(notes, function(n) list(id = n$id, created = if (chr(n$created)) n$created else "", edited = if (chr(n$edited)) n$edited else "", text = n$text))
  names(notes) <- vapply(notes, `[[`, "", "id")
  if (length(notes)) out$diary <- notes[!duplicated(names(notes))]
  out$summaries <- quali_join_summaries(frame(q$summaries, base$summaries))
  if (is.list(q$matrix) && is.character(q$matrix$codes)) out$matrix <- list(codes = intersect(q$matrix$codes, names(out$codes)))
  out <- quali_tidy(out)
  ids <- c(names(out$docs), names(out$codes), names(out$link_types), names(out$diary), out$segments$id, out$links$id, out$code_links$id)
  num <- suppressWarnings(as.integer(sub("^[a-z]+", "", ids)))
  out$next_id <- max(1L, num[!is.na(num)] + 1L)
  for (nm in c("segments", "codings", "links", "attributes")) rownames(out[[nm]]) <- NULL
  out
}

# ¿No se ha hecho nada todavía? Lo que decide si el proyecto lleva QUALIA: si se
# guarda, si su botón queda resaltado y si se abre solo.
quali_is_empty <- function(q) {
  if (is.null(q)) return(TRUE)
  if (length(q$docs) || length(q$codes) || length(q$diary) || nzchar(q$memo) || nrow(q$attributes)) return(FALSE)
  any(vapply(c("es", "en"), function(l) identical(q$link_types, quali_project(l)$link_types), TRUE))
}

# Número de párrafo (desde 1) en el que está una posición del texto: los
# párrafos son las líneas no vacías, como los numera el visor.
quali_paragraph <- function(text, pos) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  starts <- c(0L, cumsum(nchar(lines) + 1L))[seq_along(lines)]
  num <- cumsum(nzchar(trimws(lines)))
  num[findInterval(pos, starts)]
}
