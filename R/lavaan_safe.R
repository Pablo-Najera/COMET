# Sintaxis de lavaan segura -------------------------------------------------------------------
#
# lavaan evalúa con R partes de la sintaxis: los modificadores (c(...)*x,
# start(...)*x, 0.5?x...) se evalúan en baseenv() al leer el modelo, y las
# definiciones y restricciones (:=, ==, <, >) se convierten en funciones de R
# que se ejecutan al estimar. Una sintaxis escrita en un proyecto ajeno (o un
# nombre de variable o una etiqueta manipulados) podría así ejecutar código
# arbitrario al abrirlo. Antes de pasar cualquier sintaxis a lavaan o semTools
# se comprueba que solo contiene lo que lavaan necesita: nombres, números,
# textos y una lista cerrada de funciones.

lavaan_modifier_functions <- c("c", "start", "label", "equal", "upper", "lower", "efa", "rv", "prior")
lavaan_math_functions <- c("+", "-", "*", "/", "^", "(", "exp", "log", "log10", "log2", "sqrt", "abs",
                           "sin", "cos", "tan", "asin", "acos", "atan", "pnorm", "dnorm", "qnorm",
                           "plogis", "qlogis", "min", "max", "sum", "prod", "mean")
lavaan_operators <- c("=~", "<~", "~*~", "~~", ":=", "==", "~", "<", ">", "|", "%")

bad_syntax <- function(msg) stop(errorCondition(paste0("Sintaxis de lavaan no permitida: ", msg),
                                                class = "comet_bad_syntax"))

# Recorre un texto marcando la profundidad de paréntesis y las comillas.
# Devuelve TRUE en las posiciones que están fuera de comillas y paréntesis.
syntax_top_level <- function(chars) {
  depth <- 0L; quote <- ""
  top <- logical(length(chars))
  for (i in seq_along(chars)) {
    ch <- chars[i]
    if (nzchar(quote)) {
      if (ch == quote) quote <- ""
      next
    }
    if (ch %in% c("\"", "'")) { quote <- ch; next }
    if (ch == "(") { depth <- depth + 1L; next }
    if (ch == ")") { depth <- depth - 1L; if (depth < 0L) bad_syntax("par\u00e9ntesis sin abrir"); next }
    top[i] <- depth == 0L
  }
  if (nzchar(quote)) bad_syntax("comillas sin cerrar")
  if (depth != 0L) bad_syntax("par\u00e9ntesis sin cerrar")
  top
}

# Parte un texto por un separador de un carácter, solo al nivel superior.
split_top <- function(s, sep) {
  chars <- strsplit(s, "", fixed = TRUE)[[1]]
  if (!length(chars)) return("")
  top <- syntax_top_level(chars)
  cut <- which(top & chars %in% sep)
  starts <- c(1L, cut + 1L); ends <- c(cut - 1L, length(chars))
  vapply(seq_along(starts), function(k) if (ends[k] >= starts[k]) paste(chars[starts[k]:ends[k]], collapse = "") else "", "")
}

# Quita los comentarios (# o ! hasta el final de la línea, fuera de comillas).
strip_syntax_comments <- function(line) {
  chars <- strsplit(line, "", fixed = TRUE)[[1]]
  quote <- ""
  for (i in seq_along(chars)) {
    ch <- chars[i]
    if (nzchar(quote)) { if (ch == quote) quote <- ""; next }
    if (ch %in% c("\"", "'")) { quote <- ch; next }
    if (ch %in% c("#", "!")) return(if (i > 1) paste(chars[1:(i - 1)], collapse = "") else "")
  }
  line
}

# Primer operador de lavaan al nivel superior: posición y operador.
find_lavaan_operator <- function(s) {
  chars <- strsplit(s, "", fixed = TRUE)[[1]]
  if (!length(chars)) return(NULL)
  top <- syntax_top_level(chars)
  for (i in seq_along(chars)) {
    if (!top[i]) next
    for (op in lavaan_operators) {
      n <- nchar(op)
      if (i + n - 1 <= length(chars) && paste(chars[i:(i + n - 1)], collapse = "") == op &&
          all(top[i:(i + n - 1)])) return(list(pos = i, op = op, n = n))
    }
  }
  NULL
}

parse_piece <- function(txt) {
  e <- tryCatch(parse(text = txt, keep.source = FALSE), error = function(e) bad_syntax(paste0("\u00ab", txt, "\u00bb")))
  if (length(e) != 1) bad_syntax(paste0("\u00ab", txt, "\u00bb"))
  e[[1]]
}

# Valor admitido en un modificador: número (también negativo), NA, texto o
# etiqueta, o una de las funciones de los modificadores con esos valores.
check_modifier_expr <- function(e, depth = 0L) {
  if (depth > 3L) bad_syntax("modificador demasiado anidado")
  if (is.symbol(e)) return(invisible(TRUE))
  if (is.atomic(e) && length(e) == 1) return(invisible(TRUE))
  if (is.call(e)) {
    fn <- e[[1]]
    if (identical(fn, as.symbol("-")) && length(e) == 2 && is.numeric(e[[2]])) return(invisible(TRUE))
    if (is.symbol(fn) && as.character(fn) %in% lavaan_modifier_functions) {
      for (a in as.list(e)[-1]) check_modifier_expr(a, depth + 1L)
      return(invisible(TRUE))
    }
    bad_syntax(paste0("funci\u00f3n \u00ab", paste(deparse(fn), collapse = ""), "\u00bb en un modificador"))
  }
  bad_syntax("modificador no v\u00e1lido")
}

# Expresión de una definición o restricción: etiquetas, números y funciones
# matemáticas.
check_lavaan_expr <- function(e) {
  if (is.symbol(e)) return(invisible(TRUE))
  if (is.atomic(e) && length(e) == 1) return(invisible(TRUE))
  if (is.call(e)) {
    fn <- e[[1]]
    if (!is.symbol(fn) || !as.character(fn) %in% lavaan_math_functions)
      bad_syntax(paste0("funci\u00f3n \u00ab", paste(deparse(fn), collapse = ""), "\u00bb"))
    for (a in as.list(e)[-1]) check_lavaan_expr(a)
    return(invisible(TRUE))
  }
  bad_syntax("expresi\u00f3n no v\u00e1lida")
}

# Un lado de una fórmula: términos unidos por «+»; cada término, modificadores
# unidos por «*» (o «?», valor inicial) y al final el nombre o un número.
check_formula_side <- function(side) {
  side <- trimws(side)
  if (!nzchar(side)) return(invisible(TRUE))
  for (term in split_top(side, "+")) {
    term <- trimws(term)
    if (!nzchar(term)) next
    pieces <- trimws(split_top(term, c("*", "?")))
    last <- pieces[length(pieces)]
    if (grepl("[()\"'`]", last)) bad_syntax(paste0("\u00ab", last, "\u00bb"))
    for (p in pieces[-length(pieces)]) {
      if (!nzchar(p)) next
      check_modifier_expr(parse_piece(p))
    }
  }
  invisible(TRUE)
}

#' Comprueba que una sintaxis de lavaan no ejecuta código de R
#'
#' Acepta todo lo que se escribe en un modelo de lavaan (variables, operadores,
#' modificadores con números, etiquetas y textos, definiciones y
#' restricciones con funciones matemáticas), pero no llamadas a otras
#' funciones de R, que lavaan evaluaría. Así, abrir un proyecto ajeno no puede
#' ejecutar código.
#' @param syntax Sintaxis, como texto (uno o varios elementos).
#' @return `syntax`, invisible; si no es segura, un error de clase
#'   "comet_bad_syntax".
#' @export
check_lavaan_syntax <- function(syntax) {
  if (is.null(syntax)) return(invisible(syntax))
  if (!is.character(syntax)) bad_syntax("no es texto")
  lines <- unlist(strsplit(paste(syntax, collapse = "\n"), "\n", fixed = TRUE))
  lines <- vapply(lines, strip_syntax_comments, "", USE.NAMES = FALSE)
  stmts <- character(0)
  for (ln in lines) for (s in split_top(ln, ";")) {
    s <- trimws(s)
    if (!nzchar(s)) next
    # Una línea sin operador continúa la fórmula anterior (lavaan permite
    # repartir una fórmula en varias líneas); las etiquetas de bloque
    # («group: 1») van solas.
    if (grepl("^(group|level|block|class)\\s*:\\s*[^:=]*$", s)) {
      if (grepl("[()\"'`]", s)) bad_syntax(paste0("\u00ab", s, "\u00bb"))
      next
    }
    if (is.null(find_lavaan_operator(s)) && length(stmts)) stmts[length(stmts)] <- paste(stmts[length(stmts)], s)
    else stmts <- c(stmts, s)
  }
  for (s in stmts) {
    op <- find_lavaan_operator(s)
    if (is.null(op)) bad_syntax(paste0("\u00ab", s, "\u00bb"))
    chars <- strsplit(s, "", fixed = TRUE)[[1]]
    lhs <- if (op$pos > 1) paste(chars[seq_len(op$pos - 1)], collapse = "") else ""
    rhs <- if (op$pos + op$n <= length(chars)) paste(chars[(op$pos + op$n):length(chars)], collapse = "") else ""
    if (op$op == ":=") {
      if (!grepl("^\\s*[A-Za-z._][A-Za-z0-9._]*\\s*$", lhs)) bad_syntax(paste0("\u00ab", trimws(lhs), "\u00bb"))
      check_lavaan_expr(parse_piece(rhs))
    } else if (op$op %in% c("==", "<", ">")) {
      check_lavaan_expr(parse_piece(lhs))
      check_lavaan_expr(parse_piece(rhs))
    } else {
      check_formula_side(lhs)
      check_formula_side(rhs)
    }
  }
  invisible(syntax)
}

# Llama a una función de lavaan (o de semTools) por su nombre, tras comprobar
# la sintaxis. Por su nombre y no con el objeto de la función: las versiones
# de lavaan anteriores a la 0.6-18 leen el nombre de la llamada
# (match.call()) y fallan con do.call(lavaan::cfa, ...).
lav_call <- function(fn, args, pkg = "lavaan") {
  check_lavaan_syntax(args$model)
  check_lavaan_syntax(args$configural.model)
  do.call(fn, args, envir = asNamespace(pkg))
}

# lavaanify() con la sintaxis comprobada.
safe_lavaanify <- function(syntax, ...) {
  check_lavaan_syntax(syntax)
  lavaan::lavaanify(syntax, ...)
}
