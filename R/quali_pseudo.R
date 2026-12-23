# Análisis cualitativo: ayuda para seudonimizar ---------------------------------------------
#
# quali_find_identifiers() propone lo que podría identificar a alguien;
# el investigador lo revisa y quali_pseudonymize() lo sustituye en todo el
# proyecto, recolocando los segmentos. La tabla de equivalencias nunca se
# guarda en el proyecto: la ventana la ofrece como archivo aparte.

#' Posibles datos identificativos de un proyecto cualitativo
#'
#' Propone interlocutores («Marta:»), nombres propios (palabras con mayúscula
#' que no empiezan frase), correos, teléfonos y documentos de identidad. Es
#' una ayuda, no una garantía: no detecta a quien se reconoce por el contexto.
#' @param q Proyecto cualitativo.
#' @return data.frame con el texto (`text`), su tipo (`kind`: `"speaker"`,
#'   `"name"`, `"email"`, `"phone"` o `"id"`), cuántas veces aparece (`n`), en
#'   cuántos documentos (`docs`) y un ejemplo (`example`).
#' @export
quali_find_identifiers <- function(q) {
  empty <- data.frame(text = character(0), kind = character(0), n = integer(0), docs = integer(0), example = character(0), stringsAsFactors = FALSE)
  lines <- lapply(q$docs, function(d) { l <- strsplit(d$text, "\n", fixed = TRUE)[[1]]; l[nzchar(trimws(l))] })
  all <- unlist(lines, use.names = FALSE)
  if (!length(all)) return(empty)
  grab <- function(pat, x = all) unique(unlist(regmatches(x, gregexpr(pat, x, perl = TRUE))))
  up <- "\\p{Lu}[\\p{L}'\u2019-]*\\p{Ll}[\\p{L}'\u2019-]*"
  email <- grab("[\\p{L}\\p{N}._%+-]+@[\\p{L}\\p{N}-]+(?:\\.[\\p{L}\\p{N}-]+)+")
  id <- grab("(?<![\\p{L}\\p{N}])(?:\\d{1,2}\\.?\\d{3}\\.?\\d{3}[ -]?[A-Za-z]|[XYZxyz][ -]?\\d{7}[ -]?[A-Za-z])(?![\\p{L}\\p{N}])")
  phone <- grab("(?<![\\p{L}\\p{N}.])(?:(?:\\+|00)\\d{1,3}[ .-]?)?(?:\\d[ .-]?){8}\\d(?![\\p{L}\\p{N}])")
  # Interlocutores: la marca al principio del párrafo, si se repite.
  sp <- sub(":.*$", "", grep("^\\s*[\\p{L}][\\p{L} .'\u2019-]{1,30}:(\\s|$)", all, value = TRUE, perl = TRUE))
  sp <- table(trimws(sp))
  roles <- "^(entrevistador(a|/a|es|as)?|investigador(a|/a)?|moderador(a|/a)?|participante|interviewer|researcher|moderator|participant|int|inv|mod)[ .0-9]*$"
  speaker <- names(sp)[sp >= 2 & nchar(names(sp)) > 2 & !grepl(roles, names(sp), ignore.case = TRUE)]
  # Nombres: sin la marca de interlocutor ni la primera palabra de cada frase.
  body <- sub("^\\s*[^:]{1,31}:\\s+", "", all)
  sent <- unlist(strsplit(body, "(?<=[.!?\u2026:])[ \"\u00bb\u201d)]+|[\u00ab\u201c\"\u00bf\u00a1(]+", perl = TRUE))
  sent <- sub("^\\W*[\\p{L}'\u2019-]+", "", trimws(sent), perl = TRUE)
  names_ <- grab(paste0("(?<![\\p{L}@.])", up, "(?: (?:(?:de|del|la|las|los|y|of|the) ){0,2}", up, ")*"), sent)
  # Una palabra que también aparece en minúscula no es un nombre («Bueno»).
  low <- unique(grab("(?<![\\p{L}\\p{N}@])\\p{Ll}[\\p{L}'\u2019-]*"))
  names_ <- names_[!tolower(names_) %in% low & nchar(names_) > 1 & !names_ %in% speaker]
  # Un nombre que solo aparece al empezar frase no se detecta arriba; si es un
  # interlocutor, ya está. Los que contienen un interlocutor se mantienen.
  cand <- rbind(data.frame(text = speaker, kind = rep("speaker", length(speaker))), data.frame(text = names_, kind = rep("name", length(names_))),
                data.frame(text = email, kind = rep("email", length(email))), data.frame(text = trimws(phone), kind = rep("phone", length(phone))),
                data.frame(text = id, kind = rep("id", length(id))))
  cand <- cand[!duplicated(cand$text), , drop = FALSE]
  # Un DNI con letra no es además un teléfono.
  if (!nrow(cand)) return(empty)
  cand$n <- 0L; cand$docs <- 0L; cand$example <- ""
  for (i in seq_len(nrow(cand))) {
    pat <- quali_term_pattern(cand$text[i])
    m <- lapply(lines, function(l) grep(pat, l, perl = TRUE, value = TRUE))
    cand$n[i] <- sum(vapply(unlist(m), function(x) sum(gregexpr(pat, x, perl = TRUE)[[1]] > 0), 0L))
    cand$docs[i] <- sum(lengths(m) > 0)
    x <- unlist(m, use.names = FALSE)
    # De ejemplo, una aparición dentro del texto mejor que la marca del principio.
    if (length(x)) {
      x <- c(x[regexpr(pat, x, perl = TRUE) > 3], x)[1]
      at <- regexpr(pat, x, perl = TRUE)
      cand$example[i] <- paste0(if (at > 36) "\u2026", substr(x, max(1, at - 35), at + nchar(cand$text[i]) + 34), if (nchar(x) > at + nchar(cand$text[i]) + 34) "\u2026")
    }
  }
  cand <- cand[cand$n > 0, , drop = FALSE]
  # Los interlocutores, por orden de aparición (el de la primera entrevista es
  # el Participante 1); los demás, por frecuencia.
  seen <- ifelse(cand$kind == "speaker", match(cand$text, unique(trimws(sub(":.*$", "", all)))), 0)
  cand <- cand[order(match(cand$kind, c("speaker", "name", "email", "phone", "id")), seen, -cand$n, cand$text), , drop = FALSE]
  rownames(cand) <- NULL
  cand
}

# Un término como palabra entera, tal como está o todo en mayúsculas.
quali_term_pattern <- function(terms) {
  esc <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x, perl = TRUE)
  # Los más largos primero: «Ana María» antes que «Ana».
  v <- unique(c(terms, toupper(terms)))
  v <- v[order(-nchar(v))]
  paste0("(?<![\\p{L}\\p{N}])(?:", paste(esc(v), collapse = "|"), ")(?![\\p{L}\\p{N}])")
}

# Sustituye en un texto y devuelve también cada cambio (inicio y fin en el texto
# original, desde 0, y longitud nueva), para recolocar los segmentos.
quali_replace_terms <- function(text, from, to) {
  pat <- quali_term_pattern(from)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  if (!length(lines)) return(list(text = text, edits = NULL))
  offset <- c(0L, cumsum(nchar(lines) + 1L))
  m <- gregexpr(pat, lines, perl = TRUE)
  edits <- NULL
  for (i in which(vapply(m, `[`, 0L, 1L) > 0)) {
    st <- as.integer(m[[i]]); ln <- attr(m[[i]], "match.length")
    found <- substring(lines[i], st, st + ln - 1L)
    k <- match(found, from); k[is.na(k)] <- match(found[is.na(k)], toupper(from))
    edits <- rbind(edits, data.frame(start = offset[i] + st - 1L, end = offset[i] + st - 1L + ln, len = nchar(to[k])))
    regmatches(lines[i], m[i]) <- list(to[k])
  }
  list(text = paste(lines, collapse = "\n"), edits = edits)
}

# Posición nueva tras los cambios. Un límite dentro de un nombre sustituido pasa
# al borde del nombre nuevo.
quali_shift <- function(pos, edits, end = FALSE) {
  if (is.null(edits)) return(as.integer(pos))
  vapply(pos, function(p) {
    before <- edits$end <= p
    s <- sum(edits$len[before] - (edits$end - edits$start)[before])
    inside <- which(edits$start < p & edits$end > p)
    if (!length(inside)) return(as.integer(p + s))
    as.integer(edits$start[inside] + s + if (end) edits$len[inside] else 0L)
  }, 0L)
}

quali_pseudonymize <- function(q, pairs) {
  from <- vapply(pairs, function(p) quali_line(p$from), ""); to <- vapply(pairs, function(p) quali_line(p$to), "")
  ok <- nzchar(from) & nzchar(to) & from != to & !duplicated(from)
  from <- from[ok]; to <- to[ok]
  if (!length(from)) quali_stop("quali.err_pseudo")
  swap <- function(x) if (is.character(x) && length(x) == 1 && nzchar(x)) quali_replace_terms(x, from, to)$text else x
  for (d in names(q$docs)) {
    r <- quali_replace_terms(q$docs[[d]]$text, from, to)
    q$docs[[d]]$text <- r$text
    i <- q$segments$doc == d
    if (any(i)) {
      q$segments$start[i] <- quali_shift(q$segments$start[i], r$edits)
      q$segments$end[i] <- quali_shift(q$segments$end[i], r$edits, TRUE)
    }
    for (f in c("name", "participant", "memo")) q$docs[[d]][[f]] <- swap(q$docs[[d]][[f]])
    q$docs[[d]]$attrs <- lapply(q$docs[[d]]$attrs, swap)
  }
  nm <- make.unique(vapply(q$docs, `[[`, "", "name"), sep = " ")
  for (i in seq_along(nm)) q$docs[[i]]$name <- nm[i]
  # También los códigos en vivo, los ejemplos y los memos.
  for (k in names(q$codes)) for (f in c("name", "definition", "include", "exclude", "example", "memo")) q$codes[[k]][[f]] <- swap(q$codes[[k]][[f]])
  for (f in c("segments", "links", "code_links")) q[[f]]$memo <- vapply(q[[f]]$memo, swap, "", USE.NAMES = FALSE)
  for (t in names(q$link_types)) for (f in c("name", quali_card_fields())) q$link_types[[t]][[f]] <- swap(q$link_types[[t]][[f]])
  q$memo <- swap(q$memo)
  q$diary <- lapply(q$diary, function(n) { n$text <- swap(n$text); n })
  # Resúmenes: también el caso, que lleva el identificador del participante.
  s <- q$summaries
  p <- startsWith(s$case, "p:")
  s$case[p] <- paste0("p:", vapply(substring(s$case[p], 3), swap, "", USE.NAMES = FALSE))
  s$text <- vapply(s$text, swap, "", USE.NAMES = FALSE)
  q$summaries <- quali_join_summaries(s)
  q
}

# Sustitutos propuestos: etiquetas («[Participante 1]») o nombres ficticios que
# no aparecen en los textos. Correos, teléfonos y documentos, siempre etiqueta.
quali_aliases <- function(q, cand, style = "labels", lang = "es") {
  k <- stats::ave(seq_len(nrow(cand)), cand$kind, FUN = seq_along)
  out <- paste0("[", vapply(cand$kind, function(z) tr(paste0("quali.p_", z), lang), ""), " ", k, "]")
  if (style != "fictional") return(unname(out))
  pool <- list(f = c("Marta", "Elena", "Irene", "Clara", "Julia", "Nuria", "Olga", "Sonia", "Alba", "Teresa", "Silvia", "Laura", "Eva", "Rosa", "Noelia", "Ver\u00f3nica"),
               m = c("Pedro", "Hugo", "Sergio", "Luis", "Mario", "Iv\u00e1n", "Andr\u00e9s", "Tom\u00e1s", "Ra\u00fal", "Bruno", "V\u00edctor", "Jorge", "Alberto", "Rub\u00e9n", "\u00d3scar", "Mateo"))
  text <- paste(vapply(q$docs, `[[`, "", "text"), collapse = "\n")
  pool <- lapply(pool, function(p) p[!vapply(p, function(x) grepl(x, text, fixed = TRUE), TRUE)])
  used <- c(f = 0L, m = 0L)
  for (i in which(cand$kind %in% c("speaker", "name"))) {
    # Solo los nombres de una palabra: los compuestos suelen ser instituciones
    # o lugares, y ahí la etiqueta es más clara.
    if (grepl(" ", cand$text[i], fixed = TRUE)) next
    g <- if (grepl("a$", cand$text[i])) "f" else "m"
    if (used[[g]] >= length(pool[[g]])) next
    used[[g]] <- used[[g]] + 1L
    out[i] <- pool[[g]][used[[g]]]
  }
  unname(out)
}
