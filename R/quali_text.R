# Análisis cualitativo: corregir textos ya codificados, buscar en todos los
# documentos, importar un libro de códigos y traer atributos de la base --------------------

# Diferencias entre dos textos, por palabras: tramos del primero (a0 a a1) que
# pasan a ser tramos del segundo (b0 a b1), en caracteres desde 0. Algoritmo de
# Myers (1986) sobre las partes que no coinciden al principio ni al final. NULL
# si los textos se parecen demasiado poco.
quali_text_diff <- function(a, b, max_d = 900L) {
  tokens <- function(x) {
    lines <- strsplit(x, "\n", fixed = TRUE)[[1]]
    tk <- regmatches(lines, gregexpr("[\\p{L}\\p{N}]+|[^\\p{L}\\p{N}]", lines, perl = TRUE))
    out <- unlist(lapply(tk, function(z) c(z, "\n")))
    out[-length(out)]
  }
  x <- tokens(a); y <- tokens(b)
  # Los símbolos poco comunes pueden dar trozos de más de un carácter.
  px <- c(0L, cumsum(nchar(x))); py <- c(0L, cumsum(nchar(y)))
  lev <- unique(c(x, y)); x <- match(x, lev); y <- match(y, lev)
  n <- length(x); m <- length(y); k <- min(n, m)
  first <- which(x[seq_len(k)] != y[seq_len(k)])[1]
  pre <- if (is.na(first)) k else first - 1L
  k <- k - pre
  first <- which(rev(x)[seq_len(k)] != rev(y)[seq_len(k)])[1]
  suf <- if (is.na(first)) k else first - 1L
  x <- x[seq_len(n - pre - suf) + pre]; y <- y[seq_len(m - pre - suf) + pre]
  n <- length(x); m <- length(y)
  none <- data.frame(a0 = integer(0), a1 = integer(0), b0 = integer(0), b1 = integer(0))
  if (!n && !m) return(none)
  keep_x <- rep(0L, n)      # con qué elemento de `y` se corresponde cada uno
  if (n && m) {
    off <- max_d + 2L
    v <- integer(2L * off + 1L)
    trace <- list(); done <- FALSE
    for (d in 0:min(max_d, n + m)) {
      trace[[d + 1L]] <- v
      for (k in seq(-d, d, by = 2L)) {
        i <- if (k == -d || (k != d && v[off + k - 1L] < v[off + k + 1L])) v[off + k + 1L] else v[off + k - 1L] + 1L
        j <- i - k
        while (i < n && j < m && x[i + 1L] == y[j + 1L]) { i <- i + 1L; j <- j + 1L }
        v[off + k] <- i
        if (i >= n && j >= m) { done <- TRUE; break }
      }
      if (done) break
    }
    if (!done) return(NULL)
    i <- n; j <- m
    for (e in d:0) {
      v <- trace[[e + 1L]]; k <- i - j
      pk <- if (k == -e || (k != e && v[off + k - 1L] < v[off + k + 1L])) k + 1L else k - 1L
      pi <- if (e) v[off + pk] else 0L; pj <- if (e) pi - pk else 0L
      while (i > pi && j > pj) { keep_x[i] <- j; i <- i - 1L; j <- j - 1L }
      i <- pi; j <- pj
    }
  }
  # De las parejas a los tramos distintos.
  hit <- which(keep_x > 0L)
  i <- c(0L, hit, n + 1L); j <- c(0L, keep_x[hit], m + 1L)
  g <- which(diff(i) > 1L | diff(j) > 1L)
  data.frame(a0 = px[pre + i[g] + 1L], a1 = px[pre + i[g + 1L]], b0 = py[pre + j[g] + 1L], b1 = py[pre + j[g + 1L]])
}

# Posición nueva del principio y del fin de cada segmento. Lo que se añade justo
# antes o justo después de un segmento queda fuera de él.
quali_move_start <- function(p, h) {
  k <- which(h$a0 <= p & p < h$a1)
  if (length(k)) return(min(h$b0[k] + (p - h$a0[k]), h$b1[k]))
  z <- h$a1 <= p
  p + sum((h$b1 - h$b0 - h$a1 + h$a0)[z])
}
quali_move_end <- function(p, h) {
  k <- which(h$a0 < p & p <= h$a1)
  if (length(k)) return(if (p == h$a1[k]) h$b1[k] else min(h$b0[k] + (p - h$a0[k]), h$b1[k]))
  z <- h$a0 < p
  p + sum((h$b1 - h$b0 - h$a1 + h$a0)[z])
}

# Recoloca los segmentos de un documento sobre su texto corregido. Si alguno se
# queda sin texto, se pide confirmación (`force`): se eliminaría.
quali_retext <- function(q, id, text, force = FALSE) {
  i <- which(q$segments$doc == id)
  old <- q$docs[[id]]$text
  if (!length(i) || identical(old, text)) return(q)
  h <- quali_text_diff(old, text)
  if (is.null(h)) quali_stop("quali.err_text_far")
  st <- vapply(q$segments$start[i], quali_move_start, 0, h = h)
  en <- vapply(q$segments$end[i], quali_move_end, 0, h = h)
  # Sin espacios en los bordes.
  for (k in seq_along(i)) if (en[k] > st[k]) {
    s <- substr(text, st[k] + 1, en[k])
    st[k] <- st[k] + nchar(s) - nchar(sub("^[ \n]+", "", s))
    en[k] <- en[k] - nchar(s) + nchar(sub("[ \n]+$", "", s))
  }
  lost <- en <= st
  if (any(lost) && !force) stop(errorCondition("quali.err_text_lost", class = "comet_quali", key = "quali.err_text_lost", n = sum(lost)))
  q$segments$start[i[!lost]] <- as.integer(st[!lost]); q$segments$end[i[!lost]] <- as.integer(en[!lost])
  if (any(lost)) q <- quali_drop_segments(q, q$segments$id[i[lost]])
  q
}

# Buscar ---------------------------------------------------------------------------------

#' Busca palabras en los textos de un proyecto cualitativo
#'
#' Sin distinguir mayúsculas ni tildes. Un asterisco al final busca por el
#' principio (`"ansi*"`) y la coma separa varios términos.
#'
#' @param q Proyecto cualitativo.
#' @param term Términos.
#' @param unit Fragmento que se propone alrededor de cada aparición: `"word"`,
#'   `"sentence"` o `"paragraph"`.
#' @param docs Identificadores de los documentos; `NULL`, todos.
#' @param skip Interlocutores cuyas intervenciones no se miran (`"E, Entrevistadora"`).
#' @return data.frame con el documento (`doc`), el fragmento (`start`, `end`,
#'   `text`) y las apariciones dentro de él (`hits`: `"inicio-fin"`, separadas
#'   por espacios), sin repetir fragmentos.
#' @export
quali_search <- function(q, term, unit = "sentence", docs = NULL, skip = "") {
  empty <- data.frame(doc = character(0), start = integer(0), end = integer(0), text = character(0), hits = character(0), stringsAsFactors = FALSE)
  docs <- if (is.null(docs)) names(q$docs) else intersect(names(q$docs), docs)
  terms <- trimws(strsplit(quali_line(term), "[,;]")[[1]])
  hits <- unique(do.call(rbind, lapply(terms[nzchar(terms)], function(t) quali_kwic_data(q, docs, t)[c("doc", "start", "end")])))
  if (is.null(hits) || !nrow(hits)) return(empty)
  who <- trimws(sub(":$", "", trimws(strsplit(skip, "[,;]")[[1]])))
  who <- tolower(who[nzchar(who)])
  out <- do.call(rbind, lapply(unique(hits$doc), function(d) {
    text <- q$docs[[d]]$text
    lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
    from <- c(0L, cumsum(nchar(lines) + 1L))[seq_along(lines)]
    h <- hits[hits$doc == d, , drop = FALSE]
    ln <- findInterval(h$start, from)
    keep <- if (length(who)) !vapply(ln, function(i) any(startsWith(tolower(trimws(lines[i])), paste0(who, ":"))), TRUE) else rep(TRUE, nrow(h))
    h <- h[keep, , drop = FALSE]; ln <- ln[keep]
    if (!nrow(h)) return(NULL)
    if (unit != "word") for (k in seq_len(nrow(h))) {
      x <- lines[ln[k]]; a <- from[ln[k]]
      # La marca del interlocutor («Marta:») no forma parte del fragmento.
      tag <- attr(regexpr("^\\s*(\\[?[\\p{L}\\p{N}_. ]{1,40}\\]?:\\s+)?", x, perl = TRUE), "match.length")
      if (a + tag > h$start[k]) tag <- 0L
      cut <- c(tag, nchar(x))
      if (unit == "sentence") {
        m <- gregexpr("[.!?\u2026]+[\"\u00bb\u201d')]*(?=\\s)", x, perl = TRUE)[[1]]
        if (m[1] > 0) cut <- sort(unique(c(cut, as.integer(m) + attr(m, "match.length") - 1L)))
        cut <- cut[cut >= tag]
      }
      s <- h$start[k] - a; e <- h$end[k] - a
      h$s0[k] <- a + max(cut[cut <= s]); h$s1[k] <- a + min(cut[cut >= e])
    } else { h$s0 <- h$start; h$s1 <- h$end }
    key <- paste(h$s0, h$s1)
    r <- h[!duplicated(key), , drop = FALSE]
    tx <- substring(text, r$s0 + 1, r$s1)
    lead <- nchar(tx) - nchar(sub("^\\s+", "", tx)); s0 <- r$s0 + lead
    tx <- trimws(tx)
    data.frame(doc = d, start = as.integer(s0), end = as.integer(s0 + nchar(tx)), text = tx,
               hits = vapply(seq_len(nrow(r)), function(i) {
                 z <- key == paste(r$s0[i], r$s1[i])
                 paste(paste0(h$start[z] - s0[i], "-", h$end[z] - s0[i]), collapse = " ")
               }, ""), stringsAsFactors = FALSE)
  }))
  if (is.null(out)) return(empty)
  out <- out[order(match(out$doc, names(q$docs)), out$start), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Libro de códigos de otro proyecto ---------------------------------------------------------

quali_code_path <- function(q, id) {
  p <- character(0)
  while (nzchar(id)) { p <- c(tolower(q$codes[[id]]$name), p); id <- q$codes[[id]]$parent }
  paste(p, collapse = "\r")
}

#' Añade el libro de códigos de otro proyecto
#'
#' Copia los códigos (con su ficha, color y escala) y, si se pide, los tipos de
#' relación. Los que ya existen (mismo nombre en la misma categoría) no se
#' duplican ni se cambian: solo se rellenan los campos de su ficha que estén
#' vacíos. No se copian textos, segmentos ni memos.
#'
#' @param q Proyecto de destino.
#' @param from Proyecto del que se copia.
#' @param codes Identificadores de los códigos de `from`; `NULL`, todos. Las
#'   categorías que los contienen se añaden siempre.
#' @param types Si se copian los tipos de relación.
#' @return Lista con el proyecto (`q`) y cuántos códigos (`codes`) y tipos
#'   (`types`) se han añadido, y cuántos códigos ya existían (`same`).
#' @export
quali_import_codebook <- function(q, from, codes = NULL, types = TRUE) {
  tree <- quali_tree(from)$id
  pick <- if (is.null(codes)) tree else intersect(tree, codes)
  for (i in pick) { p <- from$codes[[i]]$parent; while (nzchar(p)) { pick <- c(pick, p); p <- from$codes[[p]]$parent } }
  pick <- tree[tree %in% pick]
  if (!length(pick) && !isTRUE(types)) quali_stop("quali.err_code")
  fields <- setdiff(quali_card_fields(), "memo")
  fill <- function(old, new) { for (f in fields) if (!nzchar(old[[f]])) old[[f]] <- new[[f]]; old }
  have <- vapply(names(q$codes), function(i) quali_code_path(q, i), "")
  to <- character(0); n <- 0L; same <- 0L; nt <- 0L
  for (i in pick) {
    k <- from$codes[[i]]
    at <- match(quali_code_path(from, i), have)
    if (!is.na(at)) { to[[i]] <- names(q$codes)[at]; q$codes[[to[[i]]]] <- fill(q$codes[[to[[i]]]], k); same <- same + 1L; next }
    r <- quali_add_code(q, k$name, if (nzchar(k$parent)) to[[k$parent]] else "", k$color, k$levels)
    q <- r$q; to[[i]] <- r$id; n <- n + 1L
    q$codes[[r$id]] <- fill(q$codes[[r$id]], k)
  }
  if (isTRUE(types)) for (t in from$link_types) {
    at <- match(tolower(t$name), tolower(vapply(q$link_types, `[[`, "", "name")))
    id <- if (is.na(at)) { r <- quali_apply(q, list(type = "link_type_add", name = t$name, directed = t$directed)); q <- r$q; nt <- nt + 1L; r$id } else names(q$link_types)[at]
    q$link_types[[id]] <- fill(q$link_types[[id]], t)
  }
  list(q = q, codes = n, types = nt, same = same)
}

# Atributos de la base abierta en COMET -----------------------------------------------------

#' Trae atributos de los participantes de una base de datos
#'
#' @param q Proyecto cualitativo.
#' @param ds Base de datos ([comet_dataset()]).
#' @param key Variable de `ds` con el identificador del participante.
#' @param vars Variables que se traen. Las que tienen etiquetas de valor toman
#'   la etiqueta. Un atributo con el mismo nombre se actualiza.
#' @return Lista con el proyecto (`q`), cuántos participantes se han encontrado
#'   (`matched`) y los que no están en la base (`missing`).
#' @export
quali_import_attributes <- function(q, ds, key, vars) {
  if (!key %in% names(ds$vars)) quali_stop("quali.err_key")
  vars <- setdiff(intersect(names(ds$vars), vars), key)
  if (!length(vars)) quali_stop("quali.err_attr_pick")
  norm <- function(x) tolower(trimws(as.character(x)))
  part <- vapply(q$docs, `[[`, "", "participant")
  if (!any(nzchar(part))) quali_stop("quali.err_no_participants")
  a <- norm(ds$data[[key]])
  if (anyDuplicated(a[!is.na(a) & nzchar(a)])) quali_stop("quali.err_key_dup")
  row <- ifelse(nzchar(part), match(norm(part), a), NA)
  if (all(is.na(row))) quali_stop("quali.err_attr_none")
  for (v in vars) {
    x <- ds$data[[v]]; lab <- ds$vars[[v]]$values
    coded <- is.data.frame(lab) && nrow(lab) > 0
    num <- is.numeric(x) && !coded
    txt <- if (is.numeric(x)) vapply(x, function(z) if (is.na(z)) "" else format(z, digits = 15, trim = TRUE), "") else as.character(x)
    txt[is.na(txt)] <- ""
    if (coded) { m <- match(txt, as.character(lab$value)); txt[!is.na(m)] <- lab$label[m[!is.na(m)]] }
    at <- match(tolower(v), tolower(q$attributes$name))
    if (is.na(at)) { q$attributes[nrow(q$attributes) + 1L, ] <- list(quali_line(v), if (num) "number" else "text"); at <- nrow(q$attributes) }
    # Un atributo numérico que recibe texto pasa a ser de texto.
    else if (!num) q$attributes$type[at] <- "text"
    nm <- q$attributes$name[at]
    for (i in which(!is.na(row))) if (nzchar(quali_line(txt[row[i]]))) q$docs[[i]]$attrs[[nm]] <- quali_line(txt[row[i]])
  }
  list(q = q, matched = length(unique(norm(part[!is.na(row)]))), missing = unique(unname(part[nzchar(part) & is.na(row)])))
}
